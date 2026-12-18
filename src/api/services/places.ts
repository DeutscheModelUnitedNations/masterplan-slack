// Orte (für die OSM-Karte) und Gruppen (bequemes Bulk-Zuordnen mehrerer Personen). Beide gehören
// einer Veranstaltung, sind über `scope` aber auch im ganzen Jahrgang bzw. - nur Orte - in allen
// Jahrgängen des Projekts sichtbar (siehe visibleTo).
import { error } from '@sveltejs/kit';
import { and, asc, eq, inArray, type SQL } from 'drizzle-orm';
import type { Group, Location, Scope } from '$lib/types';
import { db, schema, type Executor } from '$api/db/db';
import { viewerOf, visibleTo } from './ownership';
import { requireName } from './people';

const { editions, events, groupMembers, groups, locations } = schema;

function parseScope(kind: 'location' | 'group', scope: unknown): Scope {
	if (scope === 'event' || scope === 'year' || (scope === 'project' && kind === 'location'))
		return scope;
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
		.select({
			id: locations.id,
			eventId: locations.eventId,
			name: locations.name,
			scope: locations.scope,
			lat: locations.lat,
			lng: locations.lng,
			address: locations.address,
			parentId: locations.parentId
		})
		.from(locations)
		.innerJoin(events, eq(events.id, locations.eventId))
		.innerJoin(editions, eq(editions.id, events.editionId))
		.where(visibleTo(locations, v))
		.orderBy(asc(locations.name));
}

const addressOf = (v: unknown) =>
	typeof v === 'string' && v.trim() ? v.trim().slice(0, 300) : null;

export async function createLocation(
	eventId: number,
	input: { name: unknown; lat?: unknown; lng?: unknown; address?: unknown }
): Promise<Location> {
	const [row] = await db
		.insert(locations)
		.values({
			eventId,
			name: requireName(input.name),
			lat: coordinate(input.lat, 90),
			lng: coordinate(input.lng, 180),
			address: addressOf(input.address)
		})
		.returning();
	return row;
}

// Ohne `address` bleibt die gespeicherte Adresse stehen.
export async function updateLocation(
	id: number,
	input: { name: unknown; lat?: unknown; lng?: unknown; address?: unknown }
): Promise<void> {
	await db
		.update(locations)
		.set({
			name: requireName(input.name),
			lat: coordinate(input.lat, 90),
			lng: coordinate(input.lng, 180),
			...(input.address === undefined ? {} : { address: addressOf(input.address) })
		})
		.where(eq(locations.id, id));
}

// ---- Verschachtelung ----------------------------------------------------------
// Ein Kind darf nie weiter sichtbar sein als sein Eltern-Ort, und der Eltern-Ort muss in der
// Veranstaltung des Kinds sichtbar sein. Beides zusammen heißt: wo das Kind sichtbar ist, ist es
// auch der Eltern-Ort - der Pfad "Landtag › Plenarsaal" bricht nie ab.

const SCOPE_RANK: Record<Scope, number> = { event: 0, year: 1, project: 2 };

interface LocInfo {
	id: number;
	eventId: number;
	scope: Scope;
	parentId: number | null;
	editionId: number;
	project: string;
}

async function locInfo(where: SQL): Promise<LocInfo[]> {
	return db
		.select({
			id: locations.id,
			eventId: locations.eventId,
			scope: locations.scope,
			parentId: locations.parentId,
			editionId: events.editionId,
			project: editions.project
		})
		.from(locations)
		.innerJoin(events, eq(events.id, locations.eventId))
		.innerJoin(editions, eq(editions.id, events.editionId))
		.where(where);
}

function checkNesting(child: LocInfo, parent: LocInfo): void {
	const visible =
		parent.eventId === child.eventId ||
		(parent.scope === 'year' && parent.editionId === child.editionId) ||
		(parent.scope === 'project' && parent.project === child.project);
	if (!visible) error(400, 'Der übergeordnete Ort ist in dieser Veranstaltung nicht sichtbar.');
	if (SCOPE_RANK[child.scope] > SCOPE_RANK[parent.scope])
		error(400, 'Ein Ort kann nicht weiter sichtbar sein als der Ort, in dem er liegt.');
}

export async function setLocationParent(id: number, parentId: number | null): Promise<void> {
	if (parentId != null) {
		const [child] = await locInfo(eq(locations.id, id));
		const [parent] = await locInfo(eq(locations.id, parentId));
		if (!child || !parent) error(404, 'Ort nicht gefunden.');
		checkNesting(child, parent);
		// Vom neuen Eltern-Ort nach oben laufen: kommt `id` vor, entstünde ein Zyklus.
		for (let cur: number | null = parentId; cur != null;) {
			if (cur === id)
				error(400, 'Ein Ort kann nicht in sich selbst oder einem seiner Unterorte liegen.');
			const [row]: { parentId: number | null }[] = await db
				.select({ parentId: locations.parentId })
				.from(locations)
				.where(eq(locations.id, cur));
			cur = row?.parentId ?? null;
		}
	}
	await db.update(locations).set({ parentId }).where(eq(locations.id, id));
}

export async function setLocationScope(id: number, scope: unknown): Promise<void> {
	const next = parseScope('location', scope);
	const [self] = await locInfo(eq(locations.id, id));
	if (!self) error(404, 'Ort nicht gefunden.');
	const changed = { ...self, scope: next };
	if (self.parentId != null) {
		const [parent] = await locInfo(eq(locations.id, self.parentId));
		if (parent) checkNesting(changed, parent);
	}
	for (const child of await locInfo(eq(locations.parentId, id))) checkNesting(child, changed);
	await db.update(locations).set({ scope: next }).where(eq(locations.id, id));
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
	const members = await q
		.select()
		.from(groupMembers)
		.where(
			inArray(
				groupMembers.groupId,
				rows.map((g) => g.id)
			)
		);
	return rows.map((g) => ({
		...g,
		personIds: members.filter((m) => m.groupId === g.id).map((m) => m.personId)
	}));
}

export async function createGroup(eventId: number, name: unknown): Promise<Group> {
	try {
		const [row] = await db
			.insert(groups)
			.values({ eventId, name: requireName(name) })
			.returning();
		return { ...row, personIds: [] };
	} catch (e) {
		rethrowDuplicate(e);
	}
}

export async function renameGroup(id: number, name: unknown): Promise<void> {
	try {
		await db
			.update(groups)
			.set({ name: requireName(name) })
			.where(eq(groups.id, id));
	} catch (e) {
		rethrowDuplicate(e);
	}
}

export async function setGroupScope(id: number, scope: unknown): Promise<void> {
	await db
		.update(groups)
		.set({ scope: parseScope('group', scope) })
		.where(eq(groups.id, id));
}

export async function deleteGroup(id: number): Promise<void> {
	await db.delete(groups).where(eq(groups.id, id));
}

export async function setGroupMember(
	groupId: number,
	personId: number,
	member: boolean
): Promise<void> {
	if (member) await db.insert(groupMembers).values({ groupId, personId }).onConflictDoNothing();
	else
		await db
			.delete(groupMembers)
			.where(and(eq(groupMembers.groupId, groupId), eq(groupMembers.personId, personId)));
}
