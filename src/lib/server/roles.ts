import { error } from '@sveltejs/kit';
import type { ResultSetHeader, RowDataPacket } from 'mysql2';
import { NO_ACCESS, PERMISSIONS, can, type Access, type Permission, type Role, type RoleAssignment } from '$lib/permissions';
import { isGlobalAdmin } from './auth';
import { db } from './db';

function parsePermissions(raw: unknown): Permission[] {
	let list: unknown = raw;
	if (typeof raw === 'string') {
		try {
			list = JSON.parse(raw);
		} catch {
			list = [];
		}
	}
	return Array.isArray(list) ? PERMISSIONS.filter((p) => list.includes(p)) : [];
}

// Einmal pro Request (hooks.server.ts): alle Rollen der Login-E-Mail zu einem Access zusammenführen.
export async function loadAccess(email: string | null): Promise<Access> {
	if (!email) return NO_ACCESS;
	const pool = await db();
	const [rows] = await pool.query<RowDataPacket[]>(
		`SELECT a.conference_id, r.permissions FROM role_assignments a
		 JOIN roles r ON r.id = a.role_id WHERE a.email = ?`,
		[email]
	);
	const global = new Set<Permission>();
	const byConference: Record<number, Set<Permission>> = {};
	for (const r of rows) {
		const target = r.conference_id == null ? global : (byConference[r.conference_id] ??= new Set());
		for (const p of parsePermissions(r.permissions)) target.add(p);
	}
	return {
		globalAdmin: isGlobalAdmin(email),
		global: [...global],
		byConference: Object.fromEntries(Object.entries(byConference).map(([id, set]) => [id, [...set]]))
	};
}

// Niemand verteilt mehr, als er selbst im jeweiligen Geltungsbereich hat - sonst könnte sich
// jemand mit roles.manage für eine Veranstaltung dort selbst alles geben.
function requireCanGrant(access: Access, permissions: Permission[], conferenceId: number | null): void {
	const missing = permissions.filter((p) => !can(access, p, conferenceId));
	if (missing.length > 0) error(403, `Du kannst nur Berechtigungen vergeben, die du selbst hast (fehlt: ${missing.join(', ')}).`);
}

function requireRoleName(name: unknown): string {
	const trimmed = typeof name === 'string' ? name.trim() : '';
	if (!trimmed) error(400, 'Name fehlt.');
	return trimmed;
}

function rethrowDuplicate(e: unknown): never {
	if ((e as { code?: string }).code === 'ER_DUP_ENTRY') error(400, 'Eine Rolle mit diesem Namen gibt es schon.');
	throw e;
}

export async function listRoles(): Promise<Role[]> {
	const pool = await db();
	const [rows] = await pool.query<RowDataPacket[]>('SELECT id, name, permissions FROM roles ORDER BY name');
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
	const pool = await db();
	try {
		const [result] = await pool.execute<ResultSetHeader>('INSERT INTO roles (name, permissions) VALUES (?, ?)', [
			role.name,
			JSON.stringify(role.permissions)
		]);
		return { id: result.insertId, ...role };
	} catch (e) {
		rethrowDuplicate(e);
	}
}

export async function updateRole(access: Access, id: number, name: unknown, permissions: unknown): Promise<void> {
	const perms = parsePermissions(permissions);
	// Auch was die Rolle schon hatte, darf nur ändern, wer es selbst hat.
	requireCanGrant(access, [...new Set([...perms, ...(await getRole(id)).permissions])], null);
	const pool = await db();
	try {
		await pool.execute('UPDATE roles SET name = ?, permissions = ? WHERE id = ?', [
			requireRoleName(name),
			JSON.stringify(perms),
			id
		]);
	} catch (e) {
		rethrowDuplicate(e);
	}
}

export async function deleteRole(access: Access, id: number): Promise<void> {
	requireCanGrant(access, (await getRole(id)).permissions, null);
	const pool = await db();
	await pool.execute('DELETE FROM roles WHERE id = ?', [id]);
}

function toAssignment(r: RowDataPacket): RoleAssignment {
	return { id: r.id, email: r.email, roleId: r.role_id, conferenceId: r.conference_id ?? null };
}

// Nur Zuweisungen aus Geltungsbereichen, in denen der Nutzer roles.manage hat.
export async function listAssignments(access: Access): Promise<RoleAssignment[]> {
	const pool = await db();
	const [rows] = await pool.query<RowDataPacket[]>(
		'SELECT id, email, role_id, conference_id FROM role_assignments ORDER BY email, id'
	);
	return rows.map(toAssignment).filter((a) => can(access, 'roles.manage', a.conferenceId));
}

export async function createAssignment(
	access: Access,
	email: unknown,
	roleId: number,
	conferenceId: number | null
): Promise<RoleAssignment> {
	const normalized = typeof email === 'string' ? email.trim().toLowerCase() : '';
	if (!/^[^@\s]+@[^@\s]+$/.test(normalized)) error(400, 'Ungültige E-Mail-Adresse.');
	if (!can(access, 'roles.manage', conferenceId)) error(403, 'Keine Berechtigung für diesen Geltungsbereich.');
	requireCanGrant(access, (await getRole(roleId)).permissions, conferenceId);

	const pool = await db();
	const [result] = await pool.execute<ResultSetHeader>(
		'INSERT INTO role_assignments (email, role_id, conference_id) VALUES (?, ?, ?)',
		[normalized, roleId, conferenceId]
	);
	return { id: result.insertId, email: normalized, roleId, conferenceId };
}

export async function deleteAssignment(access: Access, id: number): Promise<void> {
	const pool = await db();
	const [rows] = await pool.query<RowDataPacket[]>(
		'SELECT id, email, role_id, conference_id FROM role_assignments WHERE id = ?',
		[id]
	);
	if (rows.length === 0) error(404, 'Zuweisung nicht gefunden.');
	if (!can(access, 'roles.manage', toAssignment(rows[0]).conferenceId)) error(403, 'Keine Berechtigung.');
	await pool.execute('DELETE FROM role_assignments WHERE id = ?', [id]);
}
