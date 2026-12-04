import { json } from '@sveltejs/kit';
import { idParam, requirePermission } from '$api/services/guard';
import { deleteRole, updateRole } from '$api/services/roles';

export async function PATCH({ request, params, locals }) {
	requirePermission(locals.access, 'roles.manage');
	const { name, permissions } = await request.json();
	await updateRole(locals.access, idParam(params.id), name, permissions);
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	requirePermission(locals.access, 'roles.manage');
	await deleteRole(locals.access, idParam(params.id));
	return json({ ok: true });
}
