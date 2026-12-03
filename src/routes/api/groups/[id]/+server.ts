import { json } from '@sveltejs/kit';
import { requireOn } from '$lib/server/auth';
import { deleteGroup, renameGroup, setScope } from '$lib/server/schedule';

export async function PATCH({ request, params, locals }) {
	const id = Number(params.id);
	await requireOn(locals, 'groups.edit', 'group', id);
	const { name, scope } = (await request.json()) as { name?: string; scope?: string };
	if (typeof name === 'string' && name.trim()) await renameGroup(id, name.trim());
	if (scope !== undefined) await setScope('group', id, scope);
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	const id = Number(params.id);
	await requireOn(locals, 'groups.edit', 'group', id);
	await deleteGroup(id);
	return json({ ok: true });
}
