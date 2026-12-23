import { error } from '@sveltejs/kit';
import { and, asc, desc, eq, inArray, isNotNull, ne, sql } from 'drizzle-orm';
import { EVENT_KINDS, PROJECTS, type Event, type EventKind, type Project } from '#lib/types.ts';
import { db, schema, type Executor } from '#api/db/db.ts';
import { viewerOf } from './ownership';

const { drinks, drinkStrokes, editions, events, groups, locations, scheduleDays } = schema;

export type EventFields = Pick<Event, 'project' | 'year' | 'kind' | 'name'>;

// Eingaben prüfen: Projekt, Jahr und Art sind Pflicht, der Name ist optional.
export function parseEventFields(body: unknown): EventFields {
	const b = (body ?? {}) as Record<string, unknown>;
	const project = b.project as Project;
	if (!PROJECTS.some((p) => p.id === project)) error(400, 'Bitte ein Projekt wählen.');
	const kind = b.kind as EventKind;
	if (!EVENT_KINDS.some((k) => k.id === kind)) error(400, 'Bitte eine Art wählen.');
	const year = Number(b.year);
	if (!(Number.isInteger(year) && year >= 2000 && year <= 2100)) error(400, 'Ungültiger Jahrgang.');
	const name = typeof b.name === 'string' && b.name.trim() ? b.name.trim() : null;
	return { project, year, kind, name };
}

const eventColumns = {
	id: events.id,
	editionId: events.editionId,
	project: editions.project,
	year: editions.year,
	kind: events.kind,
	name: events.name
};

// Neuester Jahrgang zuerst.
export async function listEvents(): Promise<Event[]> {
	return db
		.select(eventColumns)
		.from(events)
		.innerJoin(editions, eq(editions.id, events.editionId))
		.orderBy(desc(editions.year), asc(editions.project), asc(events.id));
}

export async function getEvent(id: number): Promise<Event> {
	const [row] = await db
		.select(eventColumns)
		.from(events)
		.innerJoin(editions, eq(editions.id, events.editionId))
		.where(eq(events.id, id));
	if (!row) error(404, 'Veranstaltung nicht gefunden.');
	return row;
}

// Die laufende Veranstaltung (bis einen Tag nach dem letzten Tag), sonst die nächste, sonst die letzte.
export async function currentEvent(ids: number[], today: string): Promise<number | undefined> {
	const spans = await db
		.select({
			id: scheduleDays.eventId,
			from: sql<string>`min(${scheduleDays.date})::text`,
			until: sql<string>`(max(${scheduleDays.date}) + 1)::text`
		})
		.from(scheduleDays)
		.where(and(inArray(scheduleDays.eventId, ids), isNotNull(scheduleDays.date)))
		.groupBy(scheduleDays.eventId);
	spans.sort((a, b) => a.from.localeCompare(b.from));
	return (spans.find((s) => s.until >= today) ?? spans.at(-1))?.id;
}

// Jahrgang zu Projekt + Jahr, bei Bedarf neu angelegt.
async function editionFor(q: Executor, project: Project, year: number): Promise<number> {
	await q.insert(editions).values({ project, year }).onConflictDoNothing();
	const [row] = await q
		.select({ id: editions.id })
		.from(editions)
		.where(and(eq(editions.project, project), eq(editions.year, year)));
	return row.id;
}

export async function createEventIn(
	q: Executor,
	fields: EventFields,
	settings: Partial<typeof events.$inferInsert> = {}
): Promise<number> {
	const editionId = await editionFor(q, fields.project, fields.year);
	const [row] = await q
		.insert(events)
		.values({ ...settings, editionId, kind: fields.kind, name: fields.name })
		.returning({ id: events.id });
	return row.id;
}

export async function createEvent(fields: EventFields): Promise<Event> {
	return getEvent(await db.transaction((tx) => createEventIn(tx, fields)));
}

// Projekt/Jahr ändern geht nur, solange die Veranstaltung die einzige ihres Jahrgangs ist - dann
// wandert der ganze Jahrgang (Personen, Gruppen, Einteilungen, Rollen) mit. Sonst zeigten die
// Einteilungen der verschobenen Veranstaltung auf Personen des alten Jahrgangs.
export async function updateEvent(id: number, fields: EventFields): Promise<void> {
	const before = await getEvent(id);
	await db.transaction(async (tx) => {
		if (before.project !== fields.project || before.year !== fields.year) {
			const [{ others }] = await tx
				.select({ others: sql<number>`count(*)::int` })
				.from(events)
				.where(and(eq(events.editionId, before.editionId), ne(events.id, id)));
			if (others > 0) {
				error(
					409,
					'Der Jahrgang hat noch weitere Veranstaltungen – Projekt/Jahr kann nur geändert werden, solange es die einzige ist.'
				);
			}
			const [taken] = await tx
				.select({ id: editions.id })
				.from(editions)
				.where(and(eq(editions.project, fields.project), eq(editions.year, fields.year)));
			if (taken)
				error(
					409,
					'Diesen Jahrgang gibt es schon – zwei Jahrgänge lassen sich nicht zusammenlegen.'
				);
			await tx
				.update(editions)
				.set({ project: fields.project, year: fields.year })
				.where(eq(editions.id, before.editionId));
		}
		await tx.update(events).set({ kind: fields.kind, name: fields.name }).where(eq(events.id, id));
	});
}

// Orte/Gruppen mit Reichweite gehen an eine andere Veranstaltung über, in der sie sichtbar sind.
// Mit der letzten Veranstaltung verschwindet der Jahrgang samt Personen und Rollen-Zuweisungen.
export async function deleteEvent(id: number): Promise<void> {
	const v = await viewerOf(id);
	await db.transaction(async (tx) => {
		// Sorten mit Strichen lassen sich sonst nicht löschen, auch nicht mit der Veranstaltung
		await tx
			.delete(drinkStrokes)
			.where(
				inArray(
					drinkStrokes.drinkId,
					tx.select({ id: drinks.id }).from(drinks).where(eq(drinks.eventId, id))
				)
			);
		// Gruppennamen sind je Veranstaltung eindeutig: gleichnamige bekommen vor dem Umzug eine Nummer.
		const [next] = await tx
			.select({ id: events.id })
			.from(events)
			.where(and(eq(events.editionId, v.editionId), ne(events.id, id)))
			.orderBy(events.id)
			.limit(1);
		if (next) {
			const rows = await tx
				.select()
				.from(groups)
				.where(inArray(groups.eventId, [id, next.id]));
			const taken = new Set(rows.map((g) => g.name));
			const theirs = new Set(rows.filter((g) => g.eventId === next.id).map((g) => g.name));
			for (const g of rows.filter(
				(g) => g.eventId === id && g.scope !== 'event' && theirs.has(g.name)
			)) {
				let n = 2;
				while (taken.has(`${g.name} (${n})`)) n++;
				taken.add(`${g.name} (${n})`);
				await tx
					.update(groups)
					.set({ name: `${g.name} (${n})` })
					.where(eq(groups.id, g.id));
			}
		}
		for (const table of [locations, groups]) {
			await tx.execute(sql`
				update ${table} r set event_id = coalesce((
					select o.id from ${events} o join ${editions} oe on oe.id = o.edition_id
					where o.id <> ${id}
					  and ((r.scope = 'year' and o.edition_id = ${v.editionId}) or (r.scope = 'project' and oe.project = ${v.project}))
					order by o.id limit 1
				), r.event_id)
				where r.event_id = ${id} and r.scope <> 'event'`);
		}
		await tx.delete(events).where(eq(events.id, id));
		const [{ left }] = await tx
			.select({ left: sql<number>`count(*)::int` })
			.from(events)
			.where(eq(events.editionId, v.editionId));
		if (left === 0) await tx.delete(editions).where(eq(editions.id, v.editionId));
	});
}
