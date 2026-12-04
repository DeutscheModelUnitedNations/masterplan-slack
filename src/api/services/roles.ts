import { error } from '@sveltejs/kit';
import { asc, eq, min } from 'drizzle-orm';
import { can, type Access, type Permission, type Role, type RoleAssignment } from '$lib/permissions';
import { db, schema } from '$api/db/db';
import { parsePermissions } from './access';
import { normalizeEmail } from './people';

const { events, roleAssignments, roles } = schema;

// Niemand verteilt mehr, als er selbst im jeweiligen Geltungsbereich hat - sonst könnte sich
// jemand mit roles.manage für einen Jahrgang dort selbst alles geben. Rechte sind innerhalb eines
// Jahrgangs überall gleich, eine beliebige Veranstaltung daraus reicht zum Prüfen.
function requireCanGrant(access: Access, permissions: Permission[], eventId: number | null): void {
	const missing = permissions.filter((p) => !can(access, p, eventId));
	if (missing.length > 0) error(403, `Du kannst nur Berechtigungen vergeben, die du selbst hast (fehlt: ${missing.join(', ')}).`);
}

function requireRoleName(name: unknown): string {
	const trimmed = typeof name === 'string' ? name.trim() : '';
	if (!trimmed) error(400, 'Name fehlt.');
	return trimmed;
}

function rethrowDuplicate(e: unknown): never {
	if ((e as { cause?: { code?: string } }).cause?.code === '23505') error(400, 'Eine Rolle mit diesem Namen gibt es schon.');
	throw e;
}

export async function listRoles(): Promise<Role[]> {
	const rows = await db.select().from(roles).orderBy(asc(roles.name));
	return rows.map((r) => ({ id: r.id, name: r.name, permissions: parsePermissions(r.permissions) }));
}

async function getRole(id: number): Promise<Role> {
	const role = (await listRoles()).find((r) => r.id === id);
	if (!role) error(404, 'Rolle nicht gefunden.');
	return role;
}

export async function createRole(access: Access, name: unknown, permissions: unknown): Promise<Role> {
	const role = { name: requireRoleName(name), permissions: parsePermissions(permissions) };
	requireCanGrant(access, role.permissions, null);
	try {
		const [row] = await db.insert(roles).values(role).returning({ id: roles.id });
		return { id: row.id, ...role };
	} catch (e) {
		rethrowDuplicate(e);
	}
}

export async function updateRole(access: Access, id: number, name: unknown, permissions: unknown): Promise<void> {
	const perms = parsePermissions(permissions);
	// Auch was die Rolle schon hatte, darf nur ändern, wer es selbst hat.
	requireCanGrant(access, [...new Set([...perms, ...(await getRole(id)).permissions])], null);
	try {
		await db.update(roles).set({ name: requireRoleName(name), permissions: perms }).where(eq(roles.id, id));
	} catch (e) {
		rethrowDuplicate(e);
	}
}

export async function deleteRole(access: Access, id: number): Promise<void> {
	requireCanGrant(access, (await getRole(id)).permissions, null);
	await db.delete(roles).where(eq(roles.id, id));
}

// Eine beliebige Veranstaltung des Jahrgangs (null bei editionId null oder leerem Jahrgang).
async function anyEventOf(editionId: number | null): Promise<number | null> {
	if (editionId == null) return null;
	const [row] = await db.select({ id: min(events.id) }).from(events).where(eq(events.editionId, editionId));
	return row?.id ?? null;
}

async function canManage(access: Access, editionId: number | null): Promise<boolean> {
	if (editionId == null) return can(access, 'roles.manage');
	const eventId = await anyEventOf(editionId);
	return eventId != null && can(access, 'roles.manage', eventId);
}

// Nur Zuweisungen aus Geltungsbereichen, in denen der Nutzer roles.manage hat.
export async function listAssignments(access: Access): Promise<RoleAssignment[]> {
	const rows = await db.select().from(roleAssignments).orderBy(asc(roleAssignments.email), asc(roleAssignments.id));
	const allowed = await Promise.all(rows.map((r) => canManage(access, r.editionId)));
	return rows.filter((_, i) => allowed[i]);
}

export async function createAssignment(access: Access, email: unknown, roleId: number, editionId: number | null): Promise<RoleAssignment> {
	const normalized = normalizeEmail(email);
	if (!normalized) error(400, 'Ungültige E-Mail-Adresse.');
	const eventId = await anyEventOf(editionId);
	if (editionId != null && eventId == null) error(400, 'Unbekannter Jahrgang.');
	if (!can(access, 'roles.manage', eventId)) error(403, 'Keine Berechtigung für diesen Geltungsbereich.');
	requireCanGrant(access, (await getRole(roleId)).permissions, eventId);
	const [row] = await db
		.insert(roleAssignments)
		.values({ email: normalized, roleId, editionId })
		.onConflictDoNothing()
		.returning();
	if (!row) error(400, 'Diese Zuweisung gibt es schon.');
	return row;
}

export async function deleteAssignment(access: Access, id: number): Promise<void> {
	const [row] = await db.select().from(roleAssignments).where(eq(roleAssignments.id, id));
	if (!row) error(404, 'Zuweisung nicht gefunden.');
	if (!(await canManage(access, row.editionId))) error(403, 'Keine Berechtigung.');
	await db.delete(roleAssignments).where(eq(roleAssignments.id, id));
}
