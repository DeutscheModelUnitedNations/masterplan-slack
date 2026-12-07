// Shuttles: Startorte pro Tag (und später Status, Lagebild, Warnungen).
import { error } from '@sveltejs/kit';
import { and, eq, inArray } from 'drizzle-orm';
import { db, schema } from '$api/db/db';
import { getDay } from './schedule';
import { viewerOf } from './ownership';

const { people, personDayStarts } = schema;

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
