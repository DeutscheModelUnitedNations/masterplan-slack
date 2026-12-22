// Socket Mode: Klicks kommen über eine ausgehende Verbindung statt über /api/slack/<workspace>. Für
// die lokale Entwicklung, wo Slack die App nicht erreicht. Nur aktiv mit SLACK_APP_TOKEN_<SUFFIX>.
import { WebClient } from '@slack/web-api';
import * as env from '$app/env/private';
import { WORKSPACES, type Workspace } from '#lib/types.ts';
import { handleInteraction } from './shuttleActions';
import { appToken } from './slack';

async function connect(ws: Workspace, signal: AbortSignal): Promise<void> {
	if (signal.aborted) return;
	const again = () => void setTimeout(() => connect(ws, signal), 5000);
	try {
		const api = new WebClient(appToken(ws), {
			retryConfig: { retries: 0 },
			...(env.SLACK_API_URL ? { slackApiUrl: env.SLACK_API_URL } : {})
		});
		const { url } = await api.apps.connections.open({});
		if (signal.aborted) return;
		const socket = new WebSocket(url!);
		signal.addEventListener('abort', () => socket.close());
		// ponytail: eine lautlos abgerissene Verbindung fällt erst spät auf; für Produktion gibt es den HTTP-Weg.
		socket.onclose = again;
		socket.onmessage = async ({ data }) => {
			const message = JSON.parse(String(data));
			if (message.type === 'hello') console.log(`[slack-socket] ${ws} verbunden`);
			// Slack kündigt das Ende der Verbindung an (etwa stündlich): neu verbinden.
			if (message.type === 'disconnect') return socket.close();
			if (!message.envelope_id) return;
			let payload: object | null = null;
			try {
				if (message.type === 'interactive') payload = await handleInteraction(ws, message.payload);
			} catch (e) {
				console.error('[slack-socket]', e instanceof Error ? e.message : e);
			}
			socket.send(
				JSON.stringify({ envelope_id: message.envelope_id, ...(payload ? { payload } : {}) })
			);
		};
	} catch (e) {
		console.error(`[slack-socket] ${ws} nicht verbunden:`, e instanceof Error ? e.message : e);
		again();
	}
}

// Auf globalThis, damit ein Neuladen im Dev-Server die alten Verbindungen schließt.
const holder = globalThis as { slackSockets?: AbortController };
export const stopSlackSockets = () => holder.slackSockets?.abort();
export function startSlackSockets(): void {
	stopSlackSockets();
	holder.slackSockets = new AbortController();
	for (const ws of WORKSPACES) if (appToken(ws)) void connect(ws, holder.slackSockets.signal);
}
