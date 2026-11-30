import { json } from '@sveltejs/kit';
import { requireOn } from '$lib/server/auth';
import { deletePerson, updatePerson } from '$lib/server/schedule';

export async function PATCH({ request, params, locals }) {
	const id = Number(params.id);
	await requireOn(locals, 'people.edit', 'person', id);
	const { name, email } = (await request.json()) as { name: string; email: string | null };
	await updatePerson(id, name.trim(), email?.trim() || null);
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	const id = Number(params.id);
	await requireOn(locals, 'people.edit', 'person', id);
	await deletePerson(id);
	return json({ ok: true });
}
