// Nachgebauter Slack-Server für Checks und Browser-Tests: die App mit SLACK_API_URL=<url>/api/ starten.
// Kennt nur, was die App aufruft, und merkt sich gesendete Nachrichten (GET /_sent, POST /_reset).
// Allein: bun scripts/fakeSlack.ts [port]
import { FAKE_SLACK_USERS } from './demoData';

export const TEST_CHANNEL = 'CTEST';
// Für check-alerts.ts (MUNBW): steht in /_alerts statt /_sent und übersteht /_reset
export const ALERT_TEST_CHANNEL = 'CALERTTEST';
export const ALERT_CHANNEL = 'CALERTORGA';

// Nur in Slack, nicht unter den Demo-Personen: für den Import aus Slack (neu, Bot, deaktiviert).
export const SLACK_ONLY = [
	{ id: 'UNEW001', real_name: 'Ida Ilex', email: 'ida.ilex@example.invalid' },
	{ id: 'UNEW002', real_name: 'Nora Nuss', email: 'n.nuss@dmun.de' },
	{ id: 'UNEW003', real_name: 'Ole Olive', email: 'ole@example.invalid' },
	{ id: 'UBOT001', real_name: 'Umfrage-Bot', email: null, is_bot: true },
	{ id: 'UOLD001', real_name: 'Rita Robinie', email: 'rita@example.invalid', deleted: true }
];
// Für check-alerts.ts: Direktnachrichten an dieses Konto landen wie die Meldungen in /_alerts
export const ALERT_USER = { id: 'CALERTUSER', real_name: 'Zora Zwetschge', email: null };
// Import-Channel: alle Demo-Konten und die nur-Slack-Konten
export const IMPORT_CHANNEL = 'CTEAM';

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
	const alerts: SentMessage[] = [];
	const members = [...FAKE_SLACK_USERS, ...SLACK_ONLY, ALERT_USER].map(
		(u: {
			id: string;
			real_name: string;
			email: string | null;
			is_bot?: boolean;
			deleted?: boolean;
		}) => ({
			id: u.id,
			team_id: 'TFAKE',
			name: u.real_name.toLowerCase().replace(' ', '.'),
			real_name: u.real_name,
			deleted: !!u.deleted,
			is_bot: !!u.is_bot,
			profile: { real_name: u.real_name, ...(u.email ? { email: u.email } : {}) }
		})
	);
	const channels: Record<string, { name: string; is_private: boolean; members: string[] }> = {
		[IMPORT_CHANNEL]: {
			name: 'orga-team',
			is_private: false,
			members: members.flatMap((m) => (m.id === ALERT_USER.id ? [] : [m.id]))
		},
		[ALERT_CHANNEL]: { name: 'orga-meldungen', is_private: true, members: [] },
		CPRESSE: { name: 'presse', is_private: false, members: ['UNEW001', 'UNEW002'] },
		CVORSTAND: { name: 'vorstand', is_private: true, members: ['UNEW003'] }
	};
	let ts = 1;

	const server = Bun.serve({
		port,
		async fetch(req) {
			const { pathname } = new URL(req.url);
			if (pathname === '/_sent') return Response.json(sent);
			if (pathname === '/_alerts') return Response.json(alerts);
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
					(body.channel?.startsWith('CALERT') ? alerts : sent).push({
						method,
						channel: body.channel,
						text: body.text ?? '',
						thread_ts: body.thread_ts,
						username: body.username,
						icon_url: body.icon_url
					});
					return ok({ channel: body.channel, ts: `${Date.now() / 1000}.${ts++}` });
				case 'conversations.list':
					return ok({
						channels: Object.entries(channels).map(([id, c]) => ({
							id,
							name: c.name,
							is_private: c.is_private,
							num_members: c.members.length
						})),
						response_metadata: { next_cursor: '' }
					});
				// Der Bot ist überall drin außer in #presse
				case 'conversations.info':
					return channels[body.channel]
						? ok({ channel: { id: body.channel, is_member: body.channel !== 'CPRESSE' } })
						: Response.json({ ok: false, error: 'channel_not_found' });
				case 'conversations.members':
					return channels[body.channel]
						? ok({
								members: channels[body.channel].members,
								response_metadata: { next_cursor: '' }
							})
						: Response.json({ ok: false, error: 'channel_not_found' });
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
