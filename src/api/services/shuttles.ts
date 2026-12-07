// Shuttles: Startorte pro Tag, Status (losgefahren/angekommen/nicht mitgefahren), Lagebild.
import { error } from '@sveltejs/kit';
import { and, eq, inArray, sql } from 'drizzle-orm';
import { can, type Access } from '$lib/permissions';
import { isShuttle, overlaps } from '$lib/shuttles';
import type { ScheduleItem } from '$lib/types';
import { db, schema } from '$api/db/db';
import { listPeople } from './people';
import { getDay, listItems } from './schedule';
import { viewerOf } from './ownership';

const { people, personDayStarts, scheduleAssignments, scheduleItems } = schema;

// Alle Personen müssen zum Jahrgang der Veranstaltung gehören.
export async function requirePeopleOfEvent(personIds: number[], eventId: number): Promise<void> {
	if (personIds.length === 0) return;
	const { editionId } = await viewerOf(eventId);
	const rows = await db
		.select({ id: people.id })
		.from(people)
		.where(and(inArray(people.id, personIds), eq(people.editionId, editionId)));
	if (rows.length !== new Set(personIds).size) error(400, 'Gehört zu einer anderen Veranstaltung.');
}

// ---- Startorte --------------------------------------------------------------------

// locationId null: Startort entfernen (dann gilt das Ende des Vortags).
export async function setDayStarts(dayId: number, personIds: number[], locationId: number | null): Promise<void> {
	if (personIds.length === 0) return;
	if (locationId == null) {
		await db.delete(personDayStarts).where(and(eq(personDayStarts.dayId, dayId), inArray(personDayStarts.personId, personIds)));
		return;
	}
	await db
		.insert(personDayStarts)
		.values(personIds.map((personId) => ({ personId, dayId, locationId })))
		.onConflictDoUpdate({ target: [personDayStarts.personId, personDayStarts.dayId], set: { locationId } });
}

// Ersetzt alle Startorte von `toDayId` durch die von `fromDayId`.
export async function copyDayStarts(fromDayId: number, toDayId: number): Promise<void> {
	if (fromDayId === toDayId) error(400, 'Bitte einen anderen Tag wählen.');
	const [from, to] = await Promise.all([getDay(fromDayId), getDay(toDayId)]);
	if (from.eventId !== to.eventId) error(400, 'Gehört zu einer anderen Veranstaltung.');
	await db.transaction(async (tx) => {
		await tx.delete(personDayStarts).where(eq(personDayStarts.dayId, toDayId));
		const rows = await tx.select().from(personDayStarts).where(eq(personDayStarts.dayId, fromDayId));
		if (rows.length) await tx.insert(personDayStarts).values(rows.map((r) => ({ personId: r.personId, dayId: toDayId, locationId: r.locationId })));
	});
}

// ---- Status -----------------------------------------------------------------------
// Wer was darf, entscheidet shuttleAccess: shuttles.edit alles, Fahrer:innen (über die exakt
// hinterlegte Login-E-Mail, wie „Mein Plan“) ihr eigenes Shuttle, Mitfahrende nur „losgefahren“.

export interface ShuttleAccess {
	item: typeof scheduleItems.$inferSelect;
	editor: boolean;
	driver: boolean;
	passenger: boolean;
}

export async function shuttleAccess(email: string | null, access: Access, itemId: number): Promise<ShuttleAccess> {
	const [item] = await db.select().from(scheduleItems).where(eq(scheduleItems.id, itemId));
	if (!item || item.fromLocationId == null) error(404, 'Shuttle nicht gefunden.');
	const mine = email
		? await db
				.select({ driver: scheduleAssignments.driver })
				.from(scheduleAssignments)
				.innerJoin(people, eq(people.id, scheduleAssignments.personId))
				.where(and(eq(scheduleAssignments.itemId, itemId), eq(people.email, email.trim().toLowerCase())))
		: [];
	return { item, editor: can(access, 'shuttles.edit', item.eventId), driver: mine.some((m) => m.driver), passenger: mine.length > 0 };
}

// Zurücknehmen von „losgefahren“ nimmt auch „angekommen“ zurück; „angekommen“ setzt „losgefahren“ mit.
export async function setDeparted(itemId: number, on: boolean, email: string | null): Promise<void> {
	await db
		.update(scheduleItems)
		.set(
			on
				? { departedAt: sql`coalesce(${scheduleItems.departedAt}, now())`, departedBy: sql`coalesce(${scheduleItems.departedBy}, ${email})` }
				: { departedAt: null, departedBy: null, arrivedAt: null, arrivedBy: null }
		)
		.where(eq(scheduleItems.id, itemId));
}

export async function setArrived(itemId: number, on: boolean, email: string | null): Promise<void> {
	await db
		.update(scheduleItems)
		.set(
			on
				? {
						departedAt: sql`coalesce(${scheduleItems.departedAt}, now())`,
						departedBy: sql`coalesce(${scheduleItems.departedBy}, ${email})`,
						arrivedAt: sql`now()`,
						arrivedBy: email
					}
				: { arrivedAt: null, arrivedBy: null }
		)
		.where(eq(scheduleItems.id, itemId));
}

export async function setMissed(itemId: number, personId: number, missed: boolean): Promise<void> {
	const rows = await db
		.update(scheduleAssignments)
		.set({ missed })
		.where(and(eq(scheduleAssignments.itemId, itemId), eq(scheduleAssignments.personId, personId)))
		.returning({ id: scheduleAssignments.id });
	if (rows.length === 0) error(404, 'Die Person ist nicht in diesem Shuttle.');
}

export async function listShuttles(dayId: number): Promise<ScheduleItem[]> {
	return (await listItems([dayId])).filter(isShuttle);
}

// Alle Namen des Jahrgangs (für „Person hinzufügen“ durch Fahrer:innen - nur Namen) und, wer zur
// gleichen Zeit schon in einem anderen Shuttle sitzt.
export async function shuttlePeople(item: ShuttleAccess['item']): Promise<{ id: number; name: string; busy: string | null }[]> {
	const [persons, others] = await Promise.all([listPeople(item.eventId), listShuttles(item.dayId)]);
	const self = { time: item.time?.slice(0, 5) ?? null, endTime: item.endTime?.slice(0, 5) ?? null };
	const busy = new Map<number, string>();
	for (const other of others) {
		if (other.id === item.id || !overlaps(self, other)) continue;
		for (const p of other.personIds) if (!busy.has(p)) busy.set(p, `${other.time ?? ''} ${other.locationLabel ?? other.title}`.trim());
	}
	return persons.map((p) => ({ id: p.id, name: p.name, busy: busy.get(p.id) ?? null }));
}
