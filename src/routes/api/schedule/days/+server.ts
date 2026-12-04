import { json } from '@sveltejs/kit';
import { idParam, requireOneOf, requirePermission } from '$api/services/guard';
import { createDay, listDays } from '$api/services/schedule';

// Der Slack-Versand wählt auch einen Tag - slack.send_test reicht daher auch.
export async function GET({ url, locals }) {
	const eventId = idParam(url.searchParams.get('eventId'), 'eventId');
	requireOneOf(locals.access, ['schedule.read', 'slack.send_test'], eventId);
	return json({ days: await listDays(eventId) });
}

export async function POST({ request, locals }) {
	const { eventId, label, date } = await request.json();
	requirePermission(locals.access, 'schedule.edit', idParam(eventId, 'eventId'));
	return json({ day: await createDay(eventId, label, date) });
}
