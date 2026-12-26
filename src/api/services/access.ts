import { eq } from 'drizzle-orm';
import * as env from '$app/env/private';
import { NO_ACCESS, PERMISSIONS, type Access, type Permission } from '#lib/permissions.ts';
import { db, schema } from '#api/db/db.ts';

const { events, roleAssignments, roles } = schema;

// Global Admins stehen in ADMIN_EMAILS und haben immer alle Berechtigungen.
export function globalAdminEmails(): string[] {
	const list = (env.ADMIN_EMAILS ?? '').split(',').map((e) => e.trim().toLowerCase());
	return [...new Set(list.filter(Boolean))];
}

function isGlobalAdmin(email: string | null): boolean {
	return !!email && globalAdminEmails().includes(email);
}

// Nur bekannte Berechtigungen - alte oder vertippte Einträge fallen still weg.
export function parsePermissions(list: unknown): Permission[] {
	return Array.isArray(list) ? PERMISSIONS.filter((p) => list.includes(p)) : [];
}

// Einmal pro Request: alle Rollen der Login-E-Mail zu einem Access zusammenführen. Eine Zuweisung
// für einen Jahrgang gilt für jede seiner Veranstaltungen.
export async function loadAccess(email: string | null): Promise<Access> {
	if (!email) return NO_ACCESS;
	const rows = await db
		.select({
			editionId: roleAssignments.editionId,
			eventId: events.id,
			permissions: roles.permissions
		})
		.from(roleAssignments)
		.innerJoin(roles, eq(roles.id, roleAssignments.roleId))
		.leftJoin(events, eq(events.editionId, roleAssignments.editionId))
		.where(eq(roleAssignments.email, email));

	const global = new Set<Permission>();
	const byEvent: Record<number, Set<Permission>> = {};
	for (const r of rows) {
		if (r.editionId != null && r.eventId == null) continue; // Jahrgang ohne Veranstaltung
		const target = r.eventId == null ? global : (byEvent[r.eventId] ??= new Set());
		for (const p of parsePermissions(r.permissions)) target.add(p);
	}
	return {
		globalAdmin: isGlobalAdmin(email),
		global: [...global],
		byEvent: Object.fromEntries(Object.entries(byEvent).map(([id, set]) => [id, [...set]]))
	};
}
