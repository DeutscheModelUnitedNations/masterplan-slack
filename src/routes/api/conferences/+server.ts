import { json } from '@sveltejs/kit';
import { requireAdmin } from '$lib/server/auth';
import { createConference, listConferences, parseConferenceFields } from '$lib/server/schedule';

export async function GET({ locals }) {
	requireAdmin(locals);
	return json({ conferences: await listConferences() });
}

export async function POST({ request, locals }) {
	requireAdmin(locals);
	const conference = await createConference(parseConferenceFields(await request.json()));
	return json({ conference });
}
