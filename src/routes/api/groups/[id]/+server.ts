import { json } from '@sveltejs/kit';
import { requireOn } from '$lib/server/auth';
import { deleteGroup, renameGroup } from '$lib/server/schedule';

export async function PATCH({ request, params, locals }) {
	const id = Number(params.id);
	await requireOn(locals, 'groups.edit', 'group', id);
	const { name } = (await request.json()) as { name: string };
	await renameGroup(id, name.trim());
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	const id = Number(params.id);
	await requireOn(locals, 'groups.edit', 'group', id);
	await deleteGroup(id);
	return json({ ok: true });
}
