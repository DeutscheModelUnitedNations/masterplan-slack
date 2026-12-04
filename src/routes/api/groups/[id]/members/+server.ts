import { json } from '@sveltejs/kit';
import { idParam, requireOn, requireSameEvent } from '$api/services/guard';
import { setGroupMember } from '$api/services/places';

export async function POST({ request, params, locals }) {
	const id = idParam(params.id);
	const eventId = await requireOn(locals.access, 'groups.edit', 'group', id);
	const { personId, member } = (await request.json()) as { personId: number; member: boolean };
	await requireSameEvent('person', idParam(personId, 'personId'), eventId);
	await setGroupMember(id, personId, member);
	return json({ ok: true });
}
