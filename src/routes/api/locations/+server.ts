import { json } from '@sveltejs/kit';
import { conferenceIdParam, requireOneOf, requirePermission } from '$lib/server/auth';
import { createLocation, listLocations } from '$lib/server/schedule';

// Der Ablaufplan zeigt und wählt Orte - schedule.read reicht daher auch.
export async function GET({ url, locals }) {
	const conferenceId = conferenceIdParam(url.searchParams.get('conferenceId'));
	requireOneOf(locals, ['locations.read', 'schedule.read'], conferenceId);
	return json({ locations: await listLocations(conferenceId) });
}

export async function POST({ request, locals }) {
	const { conferenceId, name, lat, lng } = (await request.json()) as {
		conferenceId: number;
		name: string;
		lat: number | null;
		lng: number | null;
	};
	requirePermission(locals, 'locations.edit', conferenceIdParam(conferenceId));
	const location = await createLocation(conferenceId, name.trim(), lat, lng);
	return json({ location });
}
