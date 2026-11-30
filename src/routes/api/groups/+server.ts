import { json } from '@sveltejs/kit';
import { conferenceIdParam, requireOneOf, requirePermission } from '$lib/server/auth';
import { createGroup, listGroups } from '$lib/server/schedule';

// Der Ablaufplan teilt auch ganze Gruppen ein - schedule.read reicht daher auch.
export async function GET({ url, locals }) {
	const conferenceId = conferenceIdParam(url.searchParams.get('conferenceId'));
	requireOneOf(locals, ['groups.read', 'schedule.read'], conferenceId);
	return json({ groups: await listGroups(conferenceId) });
}

export async function POST({ request, locals }) {
	const { conferenceId, name } = (await request.json()) as { conferenceId: number; name: string };
	requirePermission(locals, 'groups.edit', conferenceIdParam(conferenceId));
	const group = await createGroup(conferenceId, name.trim());
	return json({ group });
}
