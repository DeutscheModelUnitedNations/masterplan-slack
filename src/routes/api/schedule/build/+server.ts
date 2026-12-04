import { json } from '@sveltejs/kit';
import { workspaceOf } from '$lib/types';
import { getEvent } from '$api/services/events';
import { idParam, requireOn } from '$api/services/guard';
import { buildMessagesForDay } from '$api/services/schedule';
import { getUsers } from '$api/services/slack';
import { workspaceParam } from '$api/services/slackParams';

export async function POST({ request, locals }) {
	const body = await request.json();
	const dayId = idParam(body.dayId, 'dayId');
	const eventId = await requireOn(locals.access, 'slack.send_test', 'day', dayId);
	const ws = workspaceParam(body.workspace) ?? workspaceOf((await getEvent(eventId)).project);
	return json({ messages: await buildMessagesForDay(dayId, await getUsers(ws)) });
}
