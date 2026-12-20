// Nachgebauter Slack-Server für Checks und Browser-Tests: die App mit SLACK_API_URL=<url>/api/ starten.
// Kennt nur, was die App aufruft, und merkt sich gesendete Nachrichten (GET /_sent, POST /_reset).
// Allein: bun scripts/fakeSlack.ts [port]
import { FAKE_SLACK_USERS } from './demoData';

export const TEST_CHANNEL = 'CTEST';

export interface SentMessage {
	method: string;
	channel: string;
	thread_ts?: string;
	text: string;
	// Absender (Agenda/Ping), falls die App einen mitschickt
	username?: string;
	icon_url?: string;
}

export function startFakeSlack(port = 9402) {
	const sent: SentMessage[] = [];
	const members = FAKE_SLACK_USERS.map((u) => ({
		id: u.id,
		team_id: 'TFAKE',
		name: u.real_name.toLowerCase().replace(' ', '.'),
		real_name: u.real_name,
		deleted: false,
		is_bot: false,
		profile: { real_name: u.real_name, ...(u.email ? { email: u.email } : {}) }
	}));
	let ts = 1;

	const server = Bun.serve({
		port,
		async fetch(req) {
			const { pathname } = new URL(req.url);
			if (pathname === '/_sent') return Response.json(sent);
			if (pathname === '/_reset') return ((sent.length = 0), Response.json({ ok: true }));
			const method = pathname.replace(/^\/api\//, '');
			const type = req.headers.get('content-type') ?? '';
			const body: Record<string, string> = type.includes('json')
				? await req.json()
				: Object.fromEntries(new URLSearchParams(await req.text()));
			const ok = (o: object = {}) => Response.json({ ok: true, ...o });
			switch (method) {
				case 'auth.test':
					return ok({ team: 'Fake-Slack', team_id: 'TFAKE', user: 'tmk-bot', user_id: 'UBOT' });
				case 'users.list':
					return ok({ members, response_metadata: { next_cursor: '' } });
				case 'users.info':
					return ok({ user: members.find((m) => m.id === body.user) ?? null });
				case 'chat.postMessage':
				case 'chat.update':
				case 'chat.postEphemeral':
					sent.push({
						method,
						channel: body.channel,
						text: body.text ?? '',
						thread_ts: body.thread_ts,
						username: body.username,
						icon_url: body.icon_url
					});
					return ok({ channel: body.channel, ts: `${Date.now() / 1000}.${ts++}` });
				case 'views.open':
				case 'views.update':
					return ok({ view: { id: 'VFAKE' } });
				default:
					return Response.json({ ok: false, error: 'unknown_method' });
			}
		}
	});
	return { url: `http://localhost:${server.port}`, sent, stop: () => server.stop(true) };
}

if (import.meta.main) {
	const { url } = startFakeSlack(Number(process.argv[2] ?? 9402));
	console.log(`Fake-Slack läuft: SLACK_API_URL=${url}/api/`);
}
