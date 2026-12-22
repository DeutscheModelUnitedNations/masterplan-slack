import { error } from '@sveltejs/kit';
import { and, eq, inArray, ne, sql } from 'drizzle-orm';
import { readPresences } from '#lib/presence.ts';
import type { Event, Person } from '#lib/types.ts';
import { db, schema, type Executor } from '#api/db/db.ts';
import { getEvent, listEvents } from './events';
import { describe, record, trashPerson } from './trash';

const { calendarLinks, drinkStrokes, groupMembers, people, personDayStarts, scheduleAssignments } =
	schema;

// Leer = keine E-Mail; sonst klein geschrieben, damit der Login-Vergleich nicht an Groß-/
// Kleinschreibung scheitert.
export function normalizeEmail(email: unknown): string | null {
	const e = typeof email === 'string' ? email.trim().toLowerCase() : '';
	if (!e) return null;
	if (!/^[^@\s]+@[^@\s]+$/.test(e)) error(400, 'Ungültige E-Mail-Adresse.');
	return e;
}

export function requireName(name: unknown): string {
	const n = typeof name === 'string' ? name.trim() : '';
	if (!n) error(400, 'Name fehlt.');
	return n;
}

function rethrowDuplicate(e: unknown): never {
	const code =
		(e as { cause?: { code?: string }; code?: string }).cause?.code ??
		(e as { code?: string }).code;
	if (code === '23505') error(400, 'Name oder E-Mail gibt es in diesem Jahrgang schon.');
	throw e;
}

// presences: nur die dieser Veranstaltung
export async function listPeople(eventId: number): Promise<Person[]> {
	const { editionId } = await getEvent(eventId);
	const rows = await db.query.people.findMany({ where: { editionId }, orderBy: { name: 'asc' } });
	return rows.map((p) => ({ ...p, presences: p.presences[eventId] ?? [] }));
}

export async function createPerson(
	eventId: number,
	name: unknown,
	email: unknown,
	noDriving = false,
	by: string | null = null
): Promise<Person> {
	const { editionId } = await getEvent(eventId);
	try {
		const [row] = await db
			.insert(people)
			.values({ editionId, name: requireName(name), email: normalizeEmail(email), noDriving })
			.returning();
		await record(db, {
			kind: 'person',
			entityId: row.id,
			text: 'Angelegt',
			by,
			eventId: null,
			editionId
		});
		return { ...row, presences: [] };
	} catch (e) {
		rethrowDuplicate(e);
	}
}

// noDriving weggelassen: bleibt, wie es ist
export async function updatePerson(
	id: number,
	name: unknown,
	email: unknown,
	noDriving?: boolean | null,
	by: string | null = null
): Promise<void> {
	try {
		const next = normalizeEmail(email);
		await db.transaction(async (tx) => {
			const [before] = await tx.select().from(people).where(eq(people.id, id));
			// Andere E-Mail: das bestätigte Slack-Konto wurde vielleicht über die alte Adresse gefunden.
			await tx
				.update(people)
				.set({ slackId: null, slackWorkspace: null })
				.where(and(eq(people.id, id), sql`${people.email} is distinct from ${next}`));
			await tx
				.update(people)
				.set({ name: requireName(name), email: next, ...(noDriving == null ? {} : { noDriving }) })
				.where(eq(people.id, id));
			// Andere E-Mail = vielleicht eine andere Person: das Kalender-Abo endet, auch wenn die alte zurückkommt.
			await tx
				.delete(calendarLinks)
				.where(and(eq(calendarLinks.personId, id), ne(calendarLinks.email, next ?? '')));
			if (before) {
				// Die E-Mail selbst steht nicht im Verlauf, nur dass sie sich geändert hat.
				const flat = (p: { name: string; email: string | null; noDriving: boolean }) => ({
					name: p.name,
					noDriving: p.noDriving ? 'ja' : 'nein'
				});
				const after = flat({
					name: requireName(name),
					email: next,
					noDriving: noDriving ?? before.noDriving
				});
				let text = describe(flat(before), after, {
					name: 'Name',
					noDriving: 'Kann/Will nicht fahren'
				});
				if (before.email !== next) text = [text, 'E-Mail geändert'].filter(Boolean).join('; ');
				await record(tx, {
					kind: 'person',
					entityId: id,
					text,
					by,
					eventId: null,
					editionId: before.editionId
				});
			}
		});
	} catch (e) {
		rethrowDuplicate(e);
	}
}

// Ersetzt die Anwesenheiten aller genannten Personen in einer Veranstaltung; leere Liste = immer da.
export async function setPresences(
	personIds: number[],
	eventId: number,
	value: unknown,
	q: Executor = db,
	by: string | null = null
): Promise<void> {
	const presences = readPresences(value);
	if (!presences) error(400, 'Ungültige Anwesenheit: Das Ende muss nach dem Beginn liegen.');
	if (!personIds.length) return;
	const key = String(eventId);
	const before = await q
		.select({ id: people.id, editionId: people.editionId, presences: people.presences })
		.from(people)
		.where(inArray(people.id, personIds));
	const next = presences.length
		? sql`${people.presences} || jsonb_build_object(${key}::text, ${JSON.stringify(presences)}::jsonb)`
		: sql`${people.presences} - ${key}::text`;
	await q.update(people).set({ presences: next }).where(inArray(people.id, personIds));
	for (const p of before)
		if (JSON.stringify(p.presences[key] ?? []) !== JSON.stringify(presences))
			await record(q, {
				kind: 'person',
				entityId: p.id,
				text: 'Anwesenheit geändert',
				by,
				eventId: null,
				editionId: p.editionId
			});
}

// Steht genau diese E-Mail bei der Person? (Eigene Angaben ohne Rolle, wie „Mein Plan“.)
export async function isOwnPerson(email: string | null, personId: number): Promise<boolean> {
	if (!email) return false;
	const [row] = await db
		.select({ email: people.email })
		.from(people)
		.where(eq(people.id, personId));
	return row?.email != null && row.email === email.trim().toLowerCase();
}

export async function deletePerson(id: number, by: string | null = null): Promise<void> {
	await db.transaction(async (tx) => {
		await trashPerson(id, by, tx);
		await tx.delete(people).where(eq(people.id, id));
	});
}

// Einteilungen und Gruppen von source auf target umhängen, source löschen, E-Mail (falls
// target keine hat) und Anwesenheiten (je Veranstaltung, die target noch nicht hat) übernehmen.
async function movePerson(q: Executor, sourceId: number, targetId: number): Promise<void> {
	const rows = await q
		.select()
		.from(people)
		.where(inArray(people.id, [sourceId, targetId]))
		.for('update');
	const source = rows.find((r) => r.id === sourceId);
	const target = rows.find((r) => r.id === targetId);
	if (!source || !target) error(404, 'Person nicht gefunden.');
	if (source.editionId !== target.editionId) error(400, 'Gehört zu einem anderen Jahrgang.');
	await q.execute(sql`
		insert into ${scheduleAssignments} (item_id, person_id, driver, responsible, added_live, missed)
		select item_id, ${targetId}, driver, responsible, added_live, missed from ${scheduleAssignments} where person_id = ${sourceId}
		on conflict (item_id, person_id) do update set driver = ${scheduleAssignments}.driver or excluded.driver,
			responsible = ${scheduleAssignments}.responsible or excluded.responsible,
			missed = ${scheduleAssignments}.missed and excluded.missed`);
	await q.execute(sql`
		insert into ${groupMembers} (group_id, person_id)
		select group_id, ${targetId} from ${groupMembers} where person_id = ${sourceId}
		on conflict do nothing`);
	await q.execute(sql`
		insert into ${personDayStarts} (person_id, day_id, location_id)
		select ${targetId}, day_id, location_id from ${personDayStarts} where person_id = ${sourceId}
		on conflict do nothing`);
	await q
		.update(drinkStrokes)
		.set({ personId: targetId })
		.where(eq(drinkStrokes.personId, sourceId));
	await q.update(drinkStrokes).set({ byId: targetId }).where(eq(drinkStrokes.byId, sourceId));
	// Erst löschen, dann die E-Mail übernehmen - sonst kollidiert sie mit dem Unique-Key.
	await q.delete(people).where(eq(people.id, sourceId));
	// Je Veranstaltung: was die Zielperson schon hat, bleibt.
	await q
		.update(people)
		.set({ presences: { ...source.presences, ...target.presences } })
		.where(eq(people.id, targetId));
	if (!target.email && source.email)
		await q.update(people).set({ email: source.email }).where(eq(people.id, targetId));
	if (!target.slackId && source.slackId)
		await q
			.update(people)
			.set({ slackId: source.slackId, slackWorkspace: source.slackWorkspace })
			.where(eq(people.id, targetId));
}

// Slack-Konto bestätigen (slackId) oder die Bestätigung lösen (null).
export async function setPersonSlack(
	personId: number,
	workspace: string,
	slackId: string | null
): Promise<void> {
	await db
		.update(people)
		.set({ slackId, slackWorkspace: slackId ? workspace : null })
		.where(eq(people.id, personId));
}

// Doppelt angelegte Person (z.B. Tippfehler im Import) in eine andere desselben Jahrgangs
// überführen - alles in einer Transaktion.
export async function mergePerson(
	sourceId: number,
	targetId: number,
	by: string | null = null
): Promise<void> {
	if (sourceId === targetId) error(400, 'Bitte eine andere Person als Ziel wählen.');
	await db.transaction(async (tx) => {
		const [source] = await tx.select().from(people).where(eq(people.id, sourceId));
		await movePerson(tx, sourceId, targetId);
		if (source)
			await record(tx, {
				kind: 'person',
				entityId: targetId,
				text: `„${source.name}“ hierher zusammengeführt`,
				by,
				eventId: null,
				editionId: source.editionId
			});
	});
}

// Alle Veranstaltungen, in deren Jahrgang eine Person mit genau dieser, explizit hinterlegten
// E-Mail steht - neuester Jahrgang zuerst. Bewusst kein Raten über das Namensschema: ein falscher
// Treffer würde fremde Zeitpläne aller Jahrgänge offenlegen. Ohne hinterlegte E-Mail kein Zugriff.
export async function findPeopleForEmail(
	email: string
): Promise<{ person: Person; event: Event }[]> {
	const normalized = email.trim().toLowerCase();
	const persons = await db.query.people.findMany({ where: { email: normalized } });
	if (persons.length === 0) return [];
	const byEdition = new Map(persons.map((p) => [p.editionId, p]));
	return (await listEvents())
		.filter((e) => byEdition.has(e.editionId))
		.map((event) => {
			const person = byEdition.get(event.editionId)!;
			return { person: { ...person, presences: person.presences[event.id] ?? [] }, event };
		});
}
