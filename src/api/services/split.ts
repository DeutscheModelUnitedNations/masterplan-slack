// Fahrt aufteilen: eine Shuttle-Fahrt wird zu einer Fahrt je Fahrzeug („Titel (1/3)“ …). Die Teilfahrten
// sind normale Fahrten (fahren, Abhaken, Slack einzeln) und teilen nur `splitId`: darüber bietet der
// Dialog an, Änderungen für alle zu übernehmen, und die Nummern stimmen nach dem Löschen wieder.
import { error } from '@sveltejs/kit';
import { and, asc, eq, inArray, sql } from 'drizzle-orm';
import { splitBase, splitTitle, type SplitPart } from '$lib/shuttles';
import { db, schema, type Executor } from '$api/db/db';
import { touchItem } from './schedule';

const { scheduleAssignments, scheduleItems, vehicles } = schema;

// Nummern einer Aufteilung neu vergeben (nach Uhrzeit); bleibt eine Fahrt übrig, ist sie wieder normal.
export async function renumberSplit(splitId: number, q: Executor = db): Promise<void> {
	const rows = await q.select({ id: scheduleItems.id, title: scheduleItems.title }).from(scheduleItems).where(eq(scheduleItems.splitId, splitId)).orderBy(sql`${scheduleItems.time} nulls last`, asc(scheduleItems.id));
	for (const [n, r] of rows.entries())
		await q.update(scheduleItems).set({ title: splitTitle(r.title, n + 1, rows.length), ...(rows.length === 1 && { splitId: null }) }).where(eq(scheduleItems.id, r.id));
}

export async function splitTrip(itemId: number, parts: SplitPart[], by: string | null): Promise<number[]> {
	if (!Array.isArray(parts) || parts.length < 2) error(400, 'Zum Aufteilen braucht es mindestens zwei Fahrzeuge.');
	return db.transaction(async (tx) => {
		const [row] = await tx.select().from(scheduleItems).where(eq(scheduleItems.id, itemId)).for('update');
		if (!row?.fromLocationId) error(400, 'Nur Shuttle-Fahrten lassen sich aufteilen.');
		const assigned = await tx.select().from(scheduleAssignments).where(eq(scheduleAssignments.itemId, itemId));
		// Jede eingeteilte Person genau einmal, Fahrer*innen fahren mit, Fahrzeuge aus derselben Veranstaltung
		const all = parts.flatMap((p) => p.personIds);
		if (all.length !== assigned.length || new Set(all).size !== all.length || !assigned.every((a) => all.includes(a.personId)))
			error(409, 'Die Einteilung hat sich inzwischen geändert. Bitte neu öffnen.');
		if (parts.some((p) => p.driverIds.some((d) => !p.personIds.includes(d)))) error(400, 'Wer fährt, muss im Fahrzeug sitzen.');
		const vehicleIds = parts.map((p) => p.vehicleId);
		if (new Set(vehicleIds).size !== vehicleIds.length) error(400, 'Jedes Fahrzeug nur einmal.');
		const own = await tx.select({ id: vehicles.id }).from(vehicles).where(and(inArray(vehicles.id, vehicleIds), eq(vehicles.eventId, row.eventId)));
		if (own.length !== vehicleIds.length) error(400, 'Fahrzeug nicht in dieser Veranstaltung.');

		const splitId = row.splitId ?? row.id;
		const ids: number[] = [];
		for (const [n, part] of parts.entries()) {
			let id = row.id;
			if (n === 0) await tx.update(scheduleItems).set({ vehicleId: part.vehicleId, splitId }).where(eq(scheduleItems.id, id));
			else {
				// Kopie ohne Status: die neue Teilfahrt ist noch nicht losgefahren
				const { id: _id, ...copy } = row;
				[{ id }] = await tx
					.insert(scheduleItems)
					.values({ ...copy, title: splitBase(row.title), vehicleId: part.vehicleId, splitId, departedAt: null, departedBy: null, arrivedAt: null, arrivedBy: null, delayMinutes: 0 })
					.returning({ id: scheduleItems.id });
			}
			for (const p of part.personIds)
				await tx.update(scheduleAssignments).set({ itemId: id, driver: part.driverIds.includes(p) }).where(and(eq(scheduleAssignments.itemId, row.id), eq(scheduleAssignments.personId, p)));
			await touchItem(id, by, tx);
			ids.push(id);
		}
		await renumberSplit(splitId, tx);
		return ids;
	});
}

// Änderungen einer Teilfahrt für die anderen übernehmen. shift: Minuten, um die sich deren Zeiten verschieben.
export type SplitField = 'route' | 'title' | 'time' | 'more';
export async function syncSplit(itemId: number, fields: SplitField[], shift: number, by: string | null): Promise<void> {
	await db.transaction(async (tx) => {
		const [row] = await tx.select().from(scheduleItems).where(eq(scheduleItems.id, itemId));
		if (!row?.splitId) error(400, 'Diese Fahrt ist nicht aufgeteilt.');
		const others = await tx.select().from(scheduleItems).where(and(eq(scheduleItems.splitId, row.splitId), sql`${scheduleItems.id} <> ${itemId}`));
		const move = (t: string | null) => (t == null ? null : sql`(${t}::time + make_interval(mins => ${shift}))::time`);
		for (const o of others) {
			await tx
				.update(scheduleItems)
				.set({
					...(fields.includes('route') && { fromLocationId: row.fromLocationId, locationId: row.locationId }),
					...(fields.includes('title') && { title: splitBase(row.title) }),
					...(fields.includes('time') && shift && { time: move(o.time), endTime: move(o.endTime) }),
					...(fields.includes('more') && { teamInfo: row.teamInfo, shuttleDetail: row.shuttleDetail, timeNote: row.timeNote })
				})
				.where(eq(scheduleItems.id, o.id));
			await touchItem(o.id, by, tx);
		}
		await renumberSplit(row.splitId, tx);
	});
}
