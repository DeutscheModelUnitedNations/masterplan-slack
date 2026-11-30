import { json } from '@sveltejs/kit';
import { conferenceIdParam, requirePermission } from '$lib/server/auth';
import { sendMessages, summarizeSend } from '$lib/server/slack';

// Echter Versand braucht slack.send_live für die Veranstaltung, deren Plan verschickt wird.
export async function POST({ request, locals }) {
	const { entries, test, conferenceId } = (await request.json()) as {
		entries: { recipient: string; text: string }[];
		test: boolean;
		conferenceId: number;
	};
	requirePermission(locals, test === false ? 'slack.send_live' : 'slack.send_test', conferenceIdParam(conferenceId));

	if (entries.length === 0) {
		return json({ message: 'Es sind keine Empfänger zum Senden ausgewählt.' });
	}

	const results = await sendMessages(entries, test !== false);
	return json({ message: summarizeSend(results) });
}
