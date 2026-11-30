import { json } from '@sveltejs/kit';
import { canSeeConference } from '$lib/permissions';
import { requirePermission } from '$lib/server/auth';
import { createConference, listConferences, parseConferenceFields } from '$lib/server/schedule';

// Jede:r sieht nur die Veranstaltungen, für die er/sie irgendeine Berechtigung hat.
export async function GET({ locals }) {
	const conferences = (await listConferences()).filter((c) => canSeeConference(locals.access, c.id));
	return json({ conferences });
}

// Anlegen braucht conferences.manage für alle Veranstaltungen - die neue gibt es ja noch nicht.
export async function POST({ request, locals }) {
	requirePermission(locals, 'conferences.manage');
	const conference = await createConference(parseConferenceFields(await request.json()));
	return json({ conference });
}
