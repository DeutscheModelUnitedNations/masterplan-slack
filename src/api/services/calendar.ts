// Kalender-Abo für „Mein Plan“. Kalender-Apps holen den Link von ihren Servern ab, ohne Login; geschützt
// ist er nur dadurch, dass er geheim ist:
//   - 256 Bit Zufall, in der Datenbank nur der SHA-256-Hash,
//   - ein Link je Person; neu erzeugen macht den alten sofort ungültig,
//   - ungültig, sobald die Person gelöscht wird oder ihre E-Mail sich ändert,
//   - ungültig 30 Tage nach dem letzten Tag des Jahrgangs,
//   - liefert nur Titel, Zeit, Ort und Fahrzeug des eigenen Plans (ohne Planungstage), keine anderen Namen.
import { createHash, randomBytes } from 'node:crypto';
import { error } from '@sveltejs/kit';
import { and, eq, max } from 'drizzle-orm';
import { toIcs } from '#lib/calendar.ts';
import { editionLabel } from '#lib/types.ts';
import { db, schema } from '#api/db/db.ts';
import { listEvents } from './events';
import { getPersonalSchedule } from './schedule';

const { calendarLinks, events, people, scheduleDays } = schema;
const KEEP_DAYS = 30;
const hash = (token: string) => createHash('sha256').update(token).digest('hex');

// Bis wann Links des Jahrgangs gelten; null = noch kein Tag mit Datum.
async function validUntil(editionId: number): Promise<string | null> {
	const [row] = await db
		.select({ last: max(scheduleDays.date) })
		.from(scheduleDays)
		.innerJoin(events, eq(events.id, scheduleDays.eventId))
		.where(eq(events.editionId, editionId));
	return row?.last
		? new Date(Date.parse(`${row.last}T00:00:00Z`) + KEEP_DAYS * 86_400_000)
				.toISOString()
				.slice(0, 10)
		: null;
}

export async function calendarStatus(
	personId: number,
	editionId: number
): Promise<{ since: Date; until: string | null } | null> {
	const [row] = await db
		.select({ since: calendarLinks.createdAt })
		.from(calendarLinks)
		.where(eq(calendarLinks.personId, personId));
	return row ? { since: row.since, until: await validUntil(editionId) } : null;
}

// Neuer Link (der alte gilt nicht mehr). Liefert das Token; es steht nirgends gespeichert.
export async function createCalendarLink(person: {
	id: number;
	email: string | null;
}): Promise<string> {
	if (!person.email) error(400, 'Ohne E-Mail gibt es kein Kalender-Abo.');
	const token = randomBytes(32).toString('base64url');
	const values = {
		personId: person.id,
		tokenHash: hash(token),
		email: person.email,
		createdAt: new Date()
	};
	await db
		.insert(calendarLinks)
		.values(values)
		.onConflictDoUpdate({ target: calendarLinks.personId, set: values });
	return token;
}

export async function deleteCalendarLink(personId: number): Promise<void> {
	await db.delete(calendarLinks).where(eq(calendarLinks.personId, personId));
}

// Der Kalender zu einem Token, oder null, wenn er (nicht mehr) gilt.
export async function calendarFeed(
	token: string,
	today = new Date().toISOString().slice(0, 10)
): Promise<string | null> {
	if (!/^[A-Za-z0-9_-]{43}$/.test(token)) return null;
	const [row] = await db
		.select({ personId: people.id, editionId: people.editionId })
		.from(calendarLinks)
		.innerJoin(
			people,
			and(eq(people.id, calendarLinks.personId), eq(people.email, calendarLinks.email))
		)
		.where(eq(calendarLinks.tokenHash, hash(token)));
	if (!row) return null;
	const until = await validUntil(row.editionId);
	if (until && today > until) return null;
	const own = (await listEvents()).filter((e) => e.editionId === row.editionId);
	if (!own.length) return null;
	const days = (await Promise.all(own.map((e) => getPersonalSchedule(row.personId, e.id)))).flat();
	return toIcs(
		`TMK-Bot: ${editionLabel(own[0])}`,
		days.map((d) => ({ date: d.day.date, items: d.items }))
	);
}
