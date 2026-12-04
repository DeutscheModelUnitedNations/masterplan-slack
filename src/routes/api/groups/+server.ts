import { json } from '@sveltejs/kit';
import { idParam, requireOneOf, requirePermission } from '$api/services/guard';
import { createGroup, listGroups } from '$api/services/places';

// Der Ablaufplan teilt auch ganze Gruppen ein - schedule.read reicht daher auch.
export async function GET({ url, locals }) {
	const eventId = idParam(url.searchParams.get('eventId'), 'eventId');
	requireOneOf(locals.access, ['groups.read', 'schedule.read'], eventId);
	return json({ groups: await listGroups(eventId) });
}

export async function POST({ request, locals }) {
	const { eventId, name } = await request.json();
	requirePermission(locals.access, 'groups.edit', idParam(eventId, 'eventId'));
	return json({ group: await createGroup(eventId, name) });
}
