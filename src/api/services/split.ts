// Fahrt aufteilen: eine Shuttle-Fahrt wird zu einer Fahrt je Fahrzeug („Titel (1/3)“ …). Die Teilfahrten
// sind normale Fahrten (fahren, Abhaken, Slack einzeln) und teilen nur `splitId`: darüber bietet der
// Dialog an, Änderungen für alle zu übernehmen, und die Nummern stimmen nach dem Löschen wieder.
import { error } from '@sveltejs/kit';
import { and, eq, inArray, isNull, sql } from 'drizzle-orm';
import { splitBase, type SplitField, type SplitPart } from '#lib/shuttles.ts';
import { parseMinutes, formatMinutes } from '#lib/utils/dates.ts';
import { db, schema } from '#api/db/db.ts';
import { renumberSplit, touchItem } from './schedule';
import { itemSnapshot, recordItem } from './trash';

const { scheduleAssignments, scheduleItems, vehicles } = schema;

export async function splitTrip(
	itemId: number,
	parts: SplitPart[],
	by: string | null
): Promise<number[]> {
	if (!Array.isArray(parts) || parts.length < 2)
		error(400, 'Zum Aufteilen braucht es mindestens zwei Fahrzeuge.');
	return db.transaction(async (tx) => {
		const [row] = await tx
			.select()
			.from(scheduleItems)
			.where(eq(scheduleItems.id, itemId))
			.for('update');
		if (!row?.fromLocationId) error(400, 'Nur Fahrten lassen sich aufteilen.');
		const assigned = await tx
			.select()
			.from(scheduleAssignments)
			.where(eq(scheduleAssignments.itemId, itemId));
		// Jede eingeteilte Person genau einmal, Fahrer*innen fahren mit, Fahrzeuge aus derselben Veranstaltung
		const all = parts.flatMap((p) => p.personIds);
		if (
			all.length !== assigned.length ||
			new Set(all).size !== all.length ||
			!assigned.every((a) => all.includes(a.personId))
		)
			error(409, 'Die Einteilung hat sich inzwischen geändert. Bitte neu öffnen.');
		if (parts.some((p) => p.driverIds.some((d) => !p.personIds.includes(d))))
			error(400, 'Wer fährt, muss im Fahrzeug sitzen.');
		const vehicleIds = parts.map((p) => p.vehicleId);
		if (new Set(vehicleIds).size !== vehicleIds.length) error(400, 'Jedes Fahrzeug nur einmal.');
		const own = await tx
			.select({ id: vehicles.id })
			.from(vehicles)
			.where(and(inArray(vehicles.id, vehicleIds), eq(vehicles.eventId, row.eventId)));
		if (own.length !== vehicleIds.length) error(400, 'Fahrzeug nicht in dieser Veranstaltung.');

		const before = await itemSnapshot(row.id, tx);
		const splitId = row.splitId ?? row.id;
		const ids: number[] = [];
		for (const [n, part] of parts.entries()) {
			let id = row.id;
			if (n === 0)
				await tx
					.update(scheduleItems)
					.set({ vehicleId: part.vehicleId, splitId })
					.where(eq(scheduleItems.id, id));
			else {
				// Kopie ohne Status: die neue Teilfahrt ist noch nicht losgefahren
				const { id: _id, ...copy } = row;
				[{ id }] = await tx
					.insert(scheduleItems)
					.values({
						...copy,
						title: splitBase(row.title),
						vehicleId: part.vehicleId,
						splitId,
						departedAt: null,
						departedBy: null,
						arrivedAt: null,
						arrivedBy: null,
						delayMinutes: 0
					})
					.returning({ id: scheduleItems.id });
			}
			for (const p of part.personIds)
				await tx
					.update(scheduleAssignments)
					.set({ itemId: id, driver: part.driverIds.includes(p) })
					.where(and(eq(scheduleAssignments.itemId, row.id), eq(scheduleAssignments.personId, p)));
			await touchItem(id, by, tx);
			ids.push(id);
		}
		await renumberSplit(splitId, tx);
		for (const id of ids) await recordItem(id, id === row.id ? before : null, by, tx);
		return ids;
	});
}

// Änderungen einer Teilfahrt für die anderen übernehmen. shift/endShift: Minuten, um die sich deren
// Abfahrt und Ankunft verschieben.
export async function syncSplit(
	itemId: number,
	fields: SplitField[],
	shift: number,
	endShift: number,
	by: string | null
): Promise<void> {
	await db.transaction(async (tx) => {
		const [row] = await tx.select().from(scheduleItems).where(eq(scheduleItems.id, itemId));
		if (!row?.splitId) error(400, 'Diese Fahrt ist nicht aufgeteilt.');
		const others = await tx
			.select()
			.from(scheduleItems)
			.where(
				and(
					eq(scheduleItems.splitId, row.splitId),
					sql`${scheduleItems.id} <> ${itemId}`,
					// Losgefahrene bleiben, wie sie waren
					isNull(scheduleItems.departedAt)
				)
			);
		// Verschieben bleibt am selben Tag: über Mitternacht wird abgelehnt statt still umgebrochen
		const move = (t: string | null, by: number) => {
			const m = parseMinutes(t);
			if (m == null) return null;
			if (m + by < 0 || m + by >= 1440)
				error(
					400,
					'Die Verschiebung ginge bei einer Teilfahrt über Mitternacht. Bitte dort von Hand ändern.'
				);
			return formatMinutes(m + by);
		};
		// „Bis“ vor „Von“ hieße Ankunft am nächsten Tag: das darf durchs Verschieben nicht umkippen
		const overnight = (from: string | null, to: string | null) =>
			from != null && to != null && parseMinutes(to)! < parseMinutes(from)!;
		const moved = (o: typeof row) => {
			const times = { time: move(o.time, shift), endTime: move(o.endTime, endShift) };
			if (overnight(times.time, times.endTime) !== overnight(o.time, o.endTime))
				error(400, 'Bei einer Teilfahrt läge „Bis“ danach vor „Von“. Bitte dort von Hand ändern.');
			return times;
		};
		const before = await Promise.all(others.map((o) => itemSnapshot(o.id, tx)));
		for (const o of others) {
			await tx
				.update(scheduleItems)
				.set({
					...(fields.includes('route') && {
						fromLocationId: row.fromLocationId,
						locationId: row.locationId
					}),
					...(fields.includes('title') && { title: splitBase(row.title) }),
					...(fields.includes('time') &&
						(shift || endShift) && {
							...moved(o),
							// Die gemeldete Verspätung galt der alten Uhrzeit
							delayMinutes: 0
						}),
					...(fields.includes('more') && {
						teamInfo: row.teamInfo,
						shuttleDetail: row.shuttleDetail,
						timeNote: row.timeNote
					})
				})
				.where(eq(scheduleItems.id, o.id));
			await touchItem(o.id, by, tx);
		}
		await renumberSplit(row.splitId, tx);
		for (const [n, o] of others.entries()) await recordItem(o.id, before[n], by, tx);
	});
}
