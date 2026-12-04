import { json } from '@sveltejs/kit';
import { idParam, requireOn, requireSameEvent } from '$api/services/guard';
import { deleteItem, updateItem } from '$api/services/schedule';

export async function PATCH({ request, params, locals }) {
	const id = idParam(params.id);
	const eventId = await requireOn(locals.access, 'schedule.edit', 'item', id);
	const { dayId, ...input } = await request.json();
	await requireSameEvent('day', idParam(dayId, 'dayId'), eventId);
	if (input.locationId) await requireSameEvent('location', idParam(input.locationId, 'locationId'), eventId);
	await updateItem(id, dayId, input);
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	const id = idParam(params.id);
	await requireOn(locals.access, 'schedule.edit', 'item', id);
	await deleteItem(id);
	return json({ ok: true });
}
