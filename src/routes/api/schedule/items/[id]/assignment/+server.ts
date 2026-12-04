import { json } from '@sveltejs/kit';
import { idParam, requireOn, requireSameEvent } from '$api/services/guard';
import { setAssignment } from '$api/services/schedule';

export async function POST({ request, params, locals }) {
	const id = idParam(params.id);
	const eventId = await requireOn(locals.access, 'schedule.edit', 'item', id);
	const { personId, assigned } = await request.json();
	await requireSameEvent('person', idParam(personId, 'personId'), eventId);
	await setAssignment(id, personId, Boolean(assigned));
	return json({ ok: true });
}
