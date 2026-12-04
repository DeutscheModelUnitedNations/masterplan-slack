import { json } from '@sveltejs/kit';
import { idParam, requirePermission } from '$api/services/guard';
import { deleteEvent, parseEventFields, updateEvent } from '$api/services/events';

export async function PATCH({ request, params, locals }) {
	const id = idParam(params.id);
	requirePermission(locals.access, 'events.manage', id);
	await updateEvent(id, parseEventFields(await request.json()));
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	const id = idParam(params.id);
	requirePermission(locals.access, 'events.manage', id);
	await deleteEvent(id);
	return json({ ok: true });
}
