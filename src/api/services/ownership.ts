import { error } from '@sveltejs/kit';
import { and, eq, or, sql, type SQL } from 'drizzle-orm';
import { db, schema, type Executor } from '#api/db/db.ts';

const { events, editions, groups, locations, people, scheduleDays, scheduleItems, vehicles } =
	schema;

export interface Viewer {
	id: number;
	editionId: number;
	project: (typeof editions.$inferSelect)['project'];
}

// Die Veranstaltung, aus deren Sicht Orte/Gruppen mit Reichweite gefiltert werden.
export async function viewerOf(eventId: number, q: Executor = db): Promise<Viewer> {
	const [row] = await q
		.select({ id: events.id, editionId: events.editionId, project: editions.project })
		.from(events)
		.innerJoin(editions, eq(editions.id, events.editionId))
		.where(eq(events.id, eventId));
	if (!row) error(404, 'Veranstaltung nicht gefunden.');
	return row;
}

// Ist eine Zeile von locations/groups (mit Besitzer-Veranstaltung `owner` und dessen Jahrgang
// `ownerEdition`) in der Veranstaltung des Viewers sichtbar? Erwartet einen Join auf
// events (Besitzer) und editions (dessen Jahrgang).
export function visibleTo(table: typeof locations | typeof groups, v: Viewer): SQL {
	return or(
		eq(table.eventId, v.id),
		and(eq(table.scope, 'year'), eq(events.editionId, v.editionId)),
		and(eq(table.scope, 'project'), eq(editions.project, v.project))
	)!;
}

// Zu welchen Veranstaltungen ein Datensatz gehört - für die Berechtigungsprüfung pro Veranstaltung.
// Personen gehören zu allen Veranstaltungen ihres Jahrgangs, Orte/Gruppen mit Reichweite zu allen,
// in denen sie sichtbar sind (die eigene zuerst).
export type OwnedKind = 'person' | 'day' | 'item' | 'location' | 'group' | 'vehicle';

export async function eventIdsOf(kind: OwnedKind, id: number): Promise<number[]> {
	let rows: { id: number }[];
	if (kind === 'person') {
		rows = await db
			.select({ id: events.id })
			.from(people)
			.innerJoin(events, eq(events.editionId, people.editionId))
			.where(eq(people.id, id));
	} else if (kind === 'day') {
		rows = await db
			.select({ id: scheduleDays.eventId })
			.from(scheduleDays)
			.where(eq(scheduleDays.id, id));
	} else if (kind === 'item') {
		rows = await db
			.select({ id: scheduleItems.eventId })
			.from(scheduleItems)
			.where(eq(scheduleItems.id, id));
	} else if (kind === 'vehicle') {
		rows = await db.select({ id: vehicles.eventId }).from(vehicles).where(eq(vehicles.id, id));
	} else {
		const table = kind === 'location' ? locations : groups;
		// Besitzer o (mit Jahrgang oe), mögliche Betrachter v (mit Jahrgang ve)
		rows = (
			await db.execute<{ id: number }>(sql`
				select v.id from ${table} r
				join ${events} o on o.id = r.event_id
				join ${editions} oe on oe.id = o.edition_id
				join ${events} v on true
				join ${editions} ve on ve.id = v.edition_id
				where r.id = ${id} and (
					v.id = o.id
					or (r.scope = 'year' and v.edition_id = o.edition_id)
					or (r.scope = 'project' and ve.project = oe.project)
				)
				order by (v.id = o.id) desc, v.id`)
		).rows;
	}
	if (rows.length === 0) error(404, 'Nicht gefunden.');
	return rows.map((r) => Number(r.id));
}
