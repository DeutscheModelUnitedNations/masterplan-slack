import { json } from '@sveltejs/kit';
import { globalAdminEmails } from '$api/services/access';
import { requirePermission, requireSomewhere } from '$api/services/guard';
import { createRole, listAssignments, listRoles } from '$api/services/roles';

export async function GET({ locals }) {
	requireSomewhere(locals.access, 'roles.manage');
	return json({ roles: await listRoles(), assignments: await listAssignments(locals.access), globalAdmins: globalAdminEmails() });
}

// Rollen gelten für alle Veranstaltungen - anlegen/ändern daher nur mit roles.manage für alle.
export async function POST({ request, locals }) {
	requirePermission(locals.access, 'roles.manage');
	const { name, permissions } = await request.json();
	return json({ role: await createRole(locals.access, name, permissions) });
}
