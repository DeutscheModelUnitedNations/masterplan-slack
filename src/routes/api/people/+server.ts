import { json } from '@sveltejs/kit';
import { idParam, requireOneOf, requirePermission } from '$api/services/guard';
import { createPerson, listPeople } from '$api/services/people';

// Der Ablaufplan braucht die Personenliste zum Einteilen - schedule.read reicht daher auch.
export async function GET({ url, locals }) {
	const eventId = idParam(url.searchParams.get('eventId'), 'eventId');
	requireOneOf(locals.access, ['people.read', 'schedule.read'], eventId);
	return json({ people: await listPeople(eventId) });
}

export async function POST({ request, locals }) {
	const { eventId, name, email } = await request.json();
	requirePermission(locals.access, 'people.edit', idParam(eventId, 'eventId'));
	return json({ person: await createPerson(eventId, name, email) });
}
