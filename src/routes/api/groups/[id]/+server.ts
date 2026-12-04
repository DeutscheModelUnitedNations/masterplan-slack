import { json } from '@sveltejs/kit';
import { idParam, requireOn } from '$api/services/guard';
import { deleteGroup, renameGroup, setGroupScope } from '$api/services/places';

export async function PATCH({ request, params, locals }) {
	const id = idParam(params.id);
	await requireOn(locals.access, 'groups.edit', 'group', id);
	const { name, scope } = (await request.json()) as { name?: string; scope?: string };
	if (typeof name === 'string' && name.trim()) await renameGroup(id, name);
	if (scope !== undefined) await setGroupScope(id, scope);
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	const id = idParam(params.id);
	await requireOn(locals.access, 'groups.edit', 'group', id);
	await deleteGroup(id);
	return json({ ok: true });
}
