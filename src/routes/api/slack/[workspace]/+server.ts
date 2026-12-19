// Interactivity-Adresse der Slack-Apps, je Workspace eine: /api/slack/munbw, /munsh, /dmun.
// Ohne Sitzung erreichbar (hooks.server.ts) - die Signatur beweist, dass Slack anfragt.
import { error, json } from '@sveltejs/kit';
import { handleInteraction, validSignature } from '$api/services/shuttleActions';
import { signingSecret, workspaceBySuffix } from '$api/services/slack';

export const POST = async ({ params, request }) => {
	const ws = workspaceBySuffix(params.workspace);
	const body = await request.text();
	if (
		!ws ||
		!validSignature(
			signingSecret(ws),
			request.headers.get('x-slack-request-timestamp'),
			request.headers.get('x-slack-signature'),
			body
		)
	)
		error(401, 'Ungültige Signatur.');
	let payload;
	try {
		payload = JSON.parse(new URLSearchParams(body).get('payload') ?? '');
	} catch {
		error(400, 'Ungültige Anfrage.');
	}
	const answer = await handleInteraction(ws, payload);
	return answer ? json(answer) : new Response(null, { status: 200 });
};
