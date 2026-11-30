import { json } from '@sveltejs/kit';
import { conferenceIdParam, requireOneOf, requirePermission } from '$lib/server/auth';
import { createPerson, listPeople } from '$lib/server/schedule';

// Der Ablaufplan braucht die Personenliste zum Einteilen - schedule.read reicht daher auch.
export async function GET({ url, locals }) {
	const conferenceId = conferenceIdParam(url.searchParams.get('conferenceId'));
	requireOneOf(locals, ['people.read', 'schedule.read'], conferenceId);
	return json({ people: await listPeople(conferenceId) });
}

export async function POST({ request, locals }) {
	const { conferenceId, name, email } = (await request.json()) as {
		conferenceId: number;
		name: string;
		email: string | null;
	};
	requirePermission(locals, 'people.edit', conferenceIdParam(conferenceId));
	const person = await createPerson(conferenceId, name.trim(), email?.trim() || null);
	return json({ person });
}
