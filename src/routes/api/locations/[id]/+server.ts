import { json } from '@sveltejs/kit';
import { requireOn } from '$lib/server/auth';
import { deleteLocation, setScope, updateLocation } from '$lib/server/schedule';

export async function PATCH({ request, params, locals }) {
	const id = Number(params.id);
	await requireOn(locals, 'locations.edit', 'location', id);
	const body = (await request.json()) as { name?: string; lat: number | null; lng: number | null; scope?: string };
	if (body.scope !== undefined) await setScope('location', id, body.scope);
	if (typeof body.name === 'string') await updateLocation(id, body.name.trim(), body.lat, body.lng);
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	const id = Number(params.id);
	await requireOn(locals, 'locations.edit', 'location', id);
	await deleteLocation(id);
	return json({ ok: true });
}
