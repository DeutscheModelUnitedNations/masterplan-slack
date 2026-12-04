import { json } from '@sveltejs/kit';
import { idParam, requireOn } from '$api/services/guard';
import { deleteLocation, setLocationScope, updateLocation } from '$api/services/places';

export async function PATCH({ request, params, locals }) {
	const id = idParam(params.id);
	await requireOn(locals.access, 'locations.edit', 'location', id);
	const body = await request.json();
	if (body.scope !== undefined) await setLocationScope(id, body.scope);
	if (typeof body.name === 'string') await updateLocation(id, body);
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	const id = idParam(params.id);
	await requireOn(locals.access, 'locations.edit', 'location', id);
	await deleteLocation(id);
	return json({ ok: true });
}
