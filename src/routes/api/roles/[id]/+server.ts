import { json } from '@sveltejs/kit';
import { requirePermission } from '$lib/server/auth';
import { deleteRole, updateRole } from '$lib/server/roles';

export async function PATCH({ request, params, locals }) {
	requirePermission(locals, 'roles.manage');
	const { name, permissions } = await request.json();
	await updateRole(locals.access, Number(params.id), name, permissions);
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	requirePermission(locals, 'roles.manage');
	await deleteRole(locals.access, Number(params.id));
	return json({ ok: true });
}
