import { error, json } from '@sveltejs/kit';
import { requireOn } from '$lib/server/auth';
import { getUsers } from '$lib/server/slack';
import { buildMessagesForDay } from '$lib/server/schedule';

export async function POST({ request, locals }) {
	const { dayId } = (await request.json()) as { dayId: number };
	if (!dayId) error(400, 'dayId fehlt.');
	await requireOn(locals, 'slack.send_test', 'day', dayId);

	const users = await getUsers();
	const messages = await buildMessagesForDay(dayId, users);
	return json({ messages });
}
