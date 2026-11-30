import { json } from '@sveltejs/kit';
import { requireOn, requireSameConference } from '$lib/server/auth';
import { setAssignment } from '$lib/server/schedule';

export async function POST({ request, params, locals }) {
	const id = Number(params.id);
	const conferenceId = await requireOn(locals, 'schedule.edit', 'item', id);
	const { personId, assigned } = (await request.json()) as { personId: number; assigned: boolean };
	await requireSameConference('person', personId, conferenceId);
	await setAssignment(id, personId, assigned);
	return json({ ok: true });
}
