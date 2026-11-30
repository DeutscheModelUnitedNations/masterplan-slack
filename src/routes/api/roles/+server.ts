import { json } from '@sveltejs/kit';
import { globalAdminEmails, requirePermission, requireSomewhere } from '$lib/server/auth';
import { createRole, listAssignments, listRoles } from '$lib/server/roles';

export async function GET({ locals }) {
	requireSomewhere(locals, 'roles.manage');
	return json({
		roles: await listRoles(),
		assignments: await listAssignments(locals.access),
		globalAdmins: globalAdminEmails()
	});
}

// Rollen gelten für alle Veranstaltungen - anlegen/ändern daher nur mit roles.manage für alle.
export async function POST({ request, locals }) {
	requirePermission(locals, 'roles.manage');
	const { name, permissions } = await request.json();
	return json({ role: await createRole(locals.access, name, permissions) });
}
