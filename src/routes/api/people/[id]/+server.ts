import { json } from '@sveltejs/kit';
import { idParam, requireOn } from '$api/services/guard';
import { deletePerson, updatePerson } from '$api/services/people';

export async function PATCH({ request, params, locals }) {
	const id = idParam(params.id);
	await requireOn(locals.access, 'people.edit', 'person', id);
	const { name, email } = await request.json();
	await updatePerson(id, name, email);
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	const id = idParam(params.id);
	await requireOn(locals.access, 'people.edit', 'person', id);
	await deletePerson(id);
	return json({ ok: true });
}
