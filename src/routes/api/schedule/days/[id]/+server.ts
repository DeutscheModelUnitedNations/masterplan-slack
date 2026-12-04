import { json } from '@sveltejs/kit';
import { idParam, requireOn } from '$api/services/guard';
import { deleteDay, updateDay } from '$api/services/schedule';

export async function PATCH({ params, request, locals }) {
	const id = idParam(params.id);
	await requireOn(locals.access, 'schedule.edit', 'day', id);
	const { label, date } = await request.json();
	await updateDay(id, label, date);
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	const id = idParam(params.id);
	await requireOn(locals.access, 'schedule.edit', 'day', id);
	await deleteDay(id);
	return json({ ok: true });
}
