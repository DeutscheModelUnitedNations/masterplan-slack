import { json } from '@sveltejs/kit';
import { idParam, requireOneOf, requirePermission } from '$api/services/guard';
import { createLocation, listLocations } from '$api/services/places';

// Der Ablaufplan zeigt und wählt Orte - schedule.read reicht daher auch.
export async function GET({ url, locals }) {
	const eventId = idParam(url.searchParams.get('eventId'), 'eventId');
	requireOneOf(locals.access, ['locations.read', 'schedule.read'], eventId);
	return json({ locations: await listLocations(eventId) });
}

export async function POST({ request, locals }) {
	const body = await request.json();
	requirePermission(locals.access, 'locations.edit', idParam(body.eventId, 'eventId'));
	return json({ location: await createLocation(body.eventId, body) });
}
