import { json } from '@sveltejs/kit';
import { requireOn, requireSameConference } from '$lib/server/auth';
import { setGroupMember } from '$lib/server/schedule';

export async function POST({ request, params, locals }) {
	const id = Number(params.id);
	const conferenceId = await requireOn(locals, 'groups.edit', 'group', id);
	const { personId, member } = (await request.json()) as { personId: number; member: boolean };
	await requireSameConference('person', personId, conferenceId);
	await setGroupMember(id, personId, member);
	return json({ ok: true });
}
