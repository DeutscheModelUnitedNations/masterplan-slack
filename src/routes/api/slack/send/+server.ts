import { json } from '@sveltejs/kit';
import { workspaceOf } from '$lib/types';
import { getEvent } from '$api/services/events';
import { idParam, requirePermission } from '$api/services/guard';
import { sendMessages, summarizeSend } from '$api/services/slack';
import { workspaceParam } from '$api/services/slackParams';

// Echter Versand braucht slack.send_live für die Veranstaltung, deren Plan verschickt wird. Der
// Workspace folgt ihrem Projekt, außer er wird für diese Anfrage ausdrücklich gewählt.
export async function POST({ request, locals }) {
	const { entries, test, eventId, workspace } = (await request.json()) as {
		entries: { recipient: string; text: string }[];
		test: boolean;
		eventId: number;
		workspace?: string;
	};
	const id = idParam(eventId, 'eventId');
	requirePermission(locals.access, test === false ? 'slack.send_live' : 'slack.send_test', id);
	if (entries.length === 0) return json({ message: 'Es sind keine Empfänger zum Senden ausgewählt.' });

	const ws = workspaceParam(workspace) ?? workspaceOf((await getEvent(id)).project);
	return json({ message: summarizeSend(await sendMessages(ws, entries, test !== false)) });
}
