import { error, json } from '@sveltejs/kit';
import { conferenceIdParam, requireOneOf, requirePermission } from '$lib/server/auth';
import { createDay, listDays } from '$lib/server/schedule';

// Der Slack-Versand wählt auch einen Tag - slack.send_test reicht daher auch.
export async function GET({ url, locals }) {
	const conferenceId = conferenceIdParam(url.searchParams.get('conferenceId'));
	requireOneOf(locals, ['schedule.read', 'slack.send_test'], conferenceId);
	return json({ days: await listDays(conferenceId) });
}

export async function POST({ request, locals }) {
	const { conferenceId, label, date } = (await request.json()) as {
		conferenceId: number;
		label: string;
		date?: string | null;
	};
	requirePermission(locals, 'schedule.edit', conferenceIdParam(conferenceId));
	if (!label?.trim()) error(400, 'Bezeichnung fehlt.');
	const day = await createDay(conferenceId, label.trim(), date ?? null);
	return json({ day });
}
