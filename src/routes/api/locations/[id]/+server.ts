import { json } from '@sveltejs/kit';
import { requireOn } from '$lib/server/auth';
import { deleteLocation, updateLocation } from '$lib/server/schedule';

export async function PATCH({ request, params, locals }) {
	const id = Number(params.id);
	await requireOn(locals, 'locations.edit', 'location', id);
	const { name, lat, lng } = (await request.json()) as { name: string; lat: number | null; lng: number | null };
	await updateLocation(id, name.trim(), lat, lng);
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	const id = Number(params.id);
	await requireOn(locals, 'locations.edit', 'location', id);
	await deleteLocation(id);
	return json({ ok: true });
}
