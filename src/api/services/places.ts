// Orte (für die OSM-Karte) und Gruppen (bequemes Bulk-Zuordnen mehrerer Personen). Beide gehören
// einer Veranstaltung, sind über `scope` aber auch im ganzen Jahrgang bzw. - nur Orte - in allen
// Jahrgängen des Projekts sichtbar (siehe visibleTo).
import { error } from '@sveltejs/kit';
import { and, asc, eq, inArray } from 'drizzle-orm';
import type { Group, Location, Scope } from '$lib/types';
import { db, schema, type Executor } from '$api/db/db';
import { viewerOf, visibleTo } from './ownership';
import { requireName } from './people';

const { editions, events, groupMembers, groups, locations } = schema;

export function parseScope(kind: 'location' | 'group', scope: unknown): Scope {
	if (scope === 'event' || scope === 'year' || (scope === 'project' && kind === 'location')) return scope;
	error(400, 'Ungültige Reichweite.');
}

function coordinate(value: unknown, max: number): number | null {
	if (value == null || value === '') return null;
	const n = Number(value);
	if (!Number.isFinite(n) || Math.abs(n) > max) error(400, 'Ungültige Koordinate.');
	return n;
}

function rethrowDuplicate(e: unknown): never {
	const code = (e as { cause?: { code?: string } }).cause?.code;
	if (code === '23505') error(400, 'Diesen Namen gibt es hier schon.');
	throw e;
}

// ---- Orte -------------------------------------------------------------------

export async function listLocations(eventId: number, q: Executor = db): Promise<Location[]> {
	const v = await viewerOf(eventId, q);
	return q
		.select({ id: locations.id, eventId: locations.eventId, name: locations.name, scope: locations.scope, lat: locations.lat, lng: locations.lng })
		.from(locations)
		.innerJoin(events, eq(events.id, locations.eventId))
		.innerJoin(editions, eq(editions.id, events.editionId))
		.where(visibleTo(locations, v))
		.orderBy(asc(locations.name));
}

export async function createLocation(eventId: number, input: { name: unknown; lat?: unknown; lng?: unknown }): Promise<Location> {
	const [row] = await db
		.insert(locations)
		.values({ eventId, name: requireName(input.name), lat: coordinate(input.lat, 90), lng: coordinate(input.lng, 180) })
		.returning();
	return row;
}

export async function updateLocation(id: number, input: { name: unknown; lat?: unknown; lng?: unknown }): Promise<void> {
	await db
		.update(locations)
		.set({ name: requireName(input.name), lat: coordinate(input.lat, 90), lng: coordinate(input.lng, 180) })
		.where(eq(locations.id, id));
}

export async function setLocationScope(id: number, scope: unknown): Promise<void> {
	await db.update(locations).set({ scope: parseScope('location', scope) }).where(eq(locations.id, id));
}

export async function deleteLocation(id: number): Promise<void> {
	await db.delete(locations).where(eq(locations.id, id));
}

// ---- Gruppen ----------------------------------------------------------------

export async function listGroups(eventId: number, q: Executor = db): Promise<Group[]> {
	const v = await viewerOf(eventId, q);
	const rows = await q
		.select({ id: groups.id, eventId: groups.eventId, name: groups.name, scope: groups.scope })
		.from(groups)
		.innerJoin(events, eq(events.id, groups.eventId))
		.innerJoin(editions, eq(editions.id, events.editionId))
		.where(visibleTo(groups, v))
		.orderBy(asc(groups.name));
	if (rows.length === 0) return [];
	const members = await q.select().from(groupMembers).where(
		inArray(
			groupMembers.groupId,
			rows.map((g) => g.id)
		)
	);
	return rows.map((g) => ({ ...g, personIds: members.filter((m) => m.groupId === g.id).map((m) => m.personId) }));
}

export async function createGroup(eventId: number, name: unknown): Promise<Group> {
	try {
		const [row] = await db.insert(groups).values({ eventId, name: requireName(name) }).returning();
		return { ...row, personIds: [] };
	} catch (e) {
		rethrowDuplicate(e);
	}
}

export async function renameGroup(id: number, name: unknown): Promise<void> {
	try {
		await db.update(groups).set({ name: requireName(name) }).where(eq(groups.id, id));
	} catch (e) {
		rethrowDuplicate(e);
	}
}

export async function setGroupScope(id: number, scope: unknown): Promise<void> {
	await db.update(groups).set({ scope: parseScope('group', scope) }).where(eq(groups.id, id));
}

export async function deleteGroup(id: number): Promise<void> {
	await db.delete(groups).where(eq(groups.id, id));
}

export async function setGroupMember(groupId: number, personId: number, member: boolean): Promise<void> {
	if (member) await db.insert(groupMembers).values({ groupId, personId }).onConflictDoNothing();
	else await db.delete(groupMembers).where(and(eq(groupMembers.groupId, groupId), eq(groupMembers.personId, personId)));
}
