// Veranstaltung kopieren, z.B. die Konferenz des Vorjahres als Vorlage: Tage (Datum verschoben),
// Programmpunkte, Fahrzeuge, Orte und Gruppen. Was die neue Veranstaltung über die Reichweite schon
// sieht (gleicher Jahrgang/Projekt), wird weiterbenutzt statt verdoppelt.
// withPeople: im selben Jahrgang bleiben Einteilungen, Tagesstarts und Mitglieder erhalten (die
// Personen sind ja dieselben); in einem anderen Jahrgang werden nur die Namen kopiert - ohne E-Mail,
// Anwesenheit und Slack-Konto, die gehören zu einem Jahr. Ohne withPeople: nur der leere Plan.
import { error } from '@sveltejs/kit';
import { and, eq, inArray } from 'drizzle-orm';
import { db, schema, type Executor } from '#api/db/db.ts';
import { createEventIn, type EventFields } from './events';
import { viewerOf } from './ownership';
import { listGroups, listLocations } from './places';

const { events, groupMembers, groups, locations, people, personDayStarts, scheduleAssignments } =
	schema;
const { scheduleDays, scheduleItems, vehicles } = schema;

// „2026-03-09“ bzw. „2026-03-09T10:00“ um days Tage verschieben; Uhrzeit bleibt.
export function shiftDate(value: string | null, days: number): string | null {
	if (!value) return value;
	const d = new Date(`${value.slice(0, 10)}T00:00:00Z`);
	d.setUTCDate(d.getUTCDate() + days);
	return d.toISOString().slice(0, 10) + value.slice(10);
}

function idMap<T extends { id: number }>(rows: T[], fresh: { id: number }[]) {
	return new Map(rows.map((r, i) => [r.id, fresh[i].id]));
}

async function copyAll(
	q: Executor,
	sourceId: number,
	targetId: number,
	days: number,
	withPeople: boolean
) {
	const source = await viewerOf(sourceId, q);
	const target = await viewerOf(targetId, q);
	const sameEdition = source.editionId === target.editionId;

	// ---- Orte: was die neue Veranstaltung nicht sieht, wird ihr Ort (Reichweite bleibt) ----
	const seen = new Set((await listLocations(targetId, q)).map((l) => l.id));
	const toCopy = (await listLocations(sourceId, q)).filter((l) => !seen.has(l.id));
	const loc = new Map<number, number>([...seen].map((id) => [id, id]));
	if (toCopy.length) {
		const fresh = await q
			.insert(locations)
			.values(toCopy.map(({ id: _i, parentId: _p, ...l }) => ({ ...l, eventId: targetId })))
			.returning({ id: locations.id });
		idMap(toCopy, fresh).forEach((v, k) => loc.set(k, v));
		for (const l of toCopy)
			if (l.parentId && loc.has(l.parentId))
				await q
					.update(locations)
					.set({ parentId: loc.get(l.parentId) })
					.where(eq(locations.id, loc.get(l.id)!));
	}
	const mapLoc = (id: number | null) => (id == null ? null : (loc.get(id) ?? null));

	// ---- Personen ----
	const person = new Map<number, number>();
	if (withPeople) {
		const rows = await q.select().from(people).where(eq(people.editionId, source.editionId));
		if (sameEdition) rows.forEach((p) => person.set(p.id, p.id));
		else if (rows.length) {
			// Gleichnamige gibt es im Ziel-Jahrgang vielleicht schon (zweite Kopie): dann die nehmen.
			const there = await q.select().from(people).where(eq(people.editionId, target.editionId));
			const byName = new Map(there.map((p) => [p.name, p.id]));
			const missing = rows.filter((p) => !byName.has(p.name));
			const fresh = missing.length
				? await q
						.insert(people)
						.values(
							missing.map((p) => ({
								editionId: target.editionId,
								name: p.name,
								noDriving: p.noDriving
							}))
						)
						.returning({ id: people.id, name: people.name })
				: [];
			fresh.forEach((p) => byName.set(p.name, p.id));
			rows.forEach((p) => person.set(p.id, byName.get(p.name)!));
		}
	}

	// ---- Gruppen ----
	const seenGroups = new Set((await listGroups(targetId, q)).map((g) => g.id));
	const sourceGroups = (await listGroups(sourceId, q)).filter((g) => !seenGroups.has(g.id));
	const taken = new Set<string>();
	for (const g of sourceGroups) {
		let name = g.name;
		for (let n = 2; taken.has(name); n++) name = `${g.name} (${n})`;
		taken.add(name);
		const [row] = await q
			.insert(groups)
			.values({ eventId: targetId, name, scope: g.scope })
			.returning({ id: groups.id });
		const members = g.personIds.filter((p) => person.has(p));
		if (members.length)
			await q
				.insert(groupMembers)
				.values(members.map((p) => ({ groupId: row.id, personId: person.get(p)! })));
	}

	// ---- Fahrzeuge ----
	const sourceVehicles = await q.select().from(vehicles).where(eq(vehicles.eventId, sourceId));
	const vehicle = sourceVehicles.length
		? idMap(
				sourceVehicles,
				await q
					.insert(vehicles)
					.values(
						sourceVehicles.map(({ id: _i, ...v }) => ({
							...v,
							eventId: targetId,
							availableFrom: shiftDate(v.availableFrom, days),
							availableUntil: shiftDate(v.availableUntil, days)
						}))
					)
					.returning({ id: vehicles.id })
			)
		: new Map<number, number>();

	// ---- Tage und Programmpunkte ----
	const sourceDays = await q
		.select()
		.from(scheduleDays)
		.where(eq(scheduleDays.eventId, sourceId))
		.orderBy(scheduleDays.sortOrder, scheduleDays.id);
	if (!sourceDays.length) return;
	const day = idMap(
		sourceDays,
		await q
			.insert(scheduleDays)
			.values(
				sourceDays.map(({ id: _i, ...d }) => ({
					...d,
					eventId: targetId,
					date: shiftDate(d.date, days)
				}))
			)
			.returning({ id: scheduleDays.id })
	);
	const items = await q.select().from(scheduleItems).where(eq(scheduleItems.eventId, sourceId));
	if (!items.length) return;
	const item = idMap(
		items,
		await q
			.insert(scheduleItems)
			.values(
				items.map((i) => ({
					dayId: day.get(i.dayId)!,
					eventId: targetId,
					time: i.time,
					endTime: i.endTime,
					timeNote: i.timeNote,
					title: i.title,
					locationId: mapLoc(i.locationId),
					fromLocationId: mapLoc(i.fromLocationId),
					vehicleId: i.vehicleId == null ? null : (vehicle.get(i.vehicleId) ?? null),
					shuttleDetail: i.shuttleDetail,
					teamInfo: i.teamInfo,
					info: i.info,
					chore: i.chore,
					sortOrder: i.sortOrder
				}))
			)
			.returning({ id: scheduleItems.id })
	);
	// Teilfahrten: dieselbe neue Nummer für alle Teile einer Fahrt
	const splits = new Map<number, number>();
	for (const i of items.filter((i) => i.splitId != null)) {
		if (!splits.has(i.splitId!)) splits.set(i.splitId!, item.get(i.splitId!) ?? item.get(i.id)!);
		await q
			.update(scheduleItems)
			.set({ splitId: splits.get(i.splitId!) })
			.where(eq(scheduleItems.id, item.get(i.id)!));
	}

	if (!person.size) return;
	// Eingeplante Einteilungen; unterwegs dazugekommene und „nicht mitgefahren“ gehören zum alten Tag.
	const assignments = await q
		.select()
		.from(scheduleAssignments)
		.where(
			and(
				inArray(scheduleAssignments.itemId, [...item.keys()]),
				eq(scheduleAssignments.addedLive, false)
			)
		);
	if (assignments.length)
		await q.insert(scheduleAssignments).values(
			assignments.map((a) => ({
				itemId: item.get(a.itemId)!,
				personId: person.get(a.personId)!,
				driver: a.driver,
				responsible: a.responsible
			}))
		);
	const starts = await q
		.select()
		.from(personDayStarts)
		.where(inArray(personDayStarts.dayId, [...day.keys()]));
	const keptStarts = starts.filter((s) => loc.has(s.locationId));
	if (keptStarts.length)
		await q.insert(personDayStarts).values(
			keptStarts.map((s) => ({
				personId: person.get(s.personId)!,
				dayId: day.get(s.dayId)!,
				locationId: loc.get(s.locationId)!
			}))
		);
}

export async function copyEvent(
	sourceId: number,
	fields: EventFields,
	days: number,
	withPeople: boolean
): Promise<number> {
	if (!Number.isInteger(days) || Math.abs(days) > 3660) error(400, 'Ungültige Verschiebung.');
	return db.transaction(async (tx) => {
		const [settings] = await tx.select().from(events).where(eq(events.id, sourceId));
		const id = await createEventIn(tx, fields, {
			shuttleLateMinutes: settings.shuttleLateMinutes,
			shuttleSlackLead: settings.shuttleSlackLead
		});
		await copyAll(tx, sourceId, id, days, withPeople);
		return id;
	});
}
