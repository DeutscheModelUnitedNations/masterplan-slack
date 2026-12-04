import { WebClient } from '@slack/web-api';
import { env } from '$env/dynamic/private';
import type { SlackStatus, SlackUser, Workspace } from '$lib/types';

// Pro Workspace ein eigener Bot-Token und Test-Channel, unter einem eigenen Suffix
// (SLACK_TOKEN_<SUFFIX>, TEST_CHANNEL_<SUFFIX>). "MUN-SH" nutzt "MUNSH".
const ENV_SUFFIX: Record<Workspace, string> = { MUNBW: 'MUNBW', 'MUN-SH': 'MUNSH', DMUN: 'DMUN' };

// Welcher Workspace gilt, entscheidet jede Anfrage selbst (aus dem Projekt der Veranstaltung) -
// es gibt keinen prozessweiten "aktuellen" Workspace mehr. Pro Workspace bleiben Client und
// Nutzerliste im Speicher.
interface WorkspaceState {
	client: WebClient;
	testChannel: string;
	users: SlackUser[];
	refreshed: string | null;
	load: Promise<void> | null;
}
const states = new Map<Workspace, WorkspaceState>();

function stateOf(ws: Workspace): WorkspaceState {
	let state = states.get(ws);
	if (!state) {
		const suffix = ENV_SUFFIX[ws];
		state = { client: new WebClient(env[`SLACK_TOKEN_${suffix}`] ?? ''), testChannel: env[`TEST_CHANNEL_${suffix}`] ?? '', users: [], refreshed: null, load: null };
		states.set(ws, state);
	}
	return state;
}

function formatAge(date: Date) {
	return new Intl.DateTimeFormat('de-DE', {
		weekday: 'long',
		day: '2-digit',
		month: 'long',
		year: 'numeric',
		hour: '2-digit',
		minute: '2-digit',
		second: '2-digit',
		timeZone: 'Europe/Berlin'
	}).format(date);
}

async function refreshUsers(state: WorkspaceState) {
	const result = await state.client.users.list({ limit: 1000 });
	state.users = (result.members ?? []).filter((m) => !m.deleted && m.real_name).map((m) => ({ id: m.id!, realName: m.real_name! }));
	state.refreshed = formatAge(new Date());
}

function ensureLoaded(state: WorkspaceState) {
	state.load ??= refreshUsers(state).catch(() => {});
	return state.load;
}

export async function getStatus(ws: Workspace): Promise<SlackStatus> {
	const state = stateOf(ws);
	await ensureLoaded(state);
	try {
		const auth = await state.client.auth.test();
		return { connected: true, team: (auth.team as string) ?? null, user: (auth.user as string) ?? null, age: state.refreshed, workspace: ws };
	} catch {
		return { connected: false, team: null, user: null, age: state.refreshed, workspace: ws };
	}
}

export async function refreshSlackData(ws: Workspace): Promise<SlackStatus> {
	const state = stateOf(ws);
	state.load = refreshUsers(state).catch(() => {});
	await state.load;
	return getStatus(ws);
}

export async function getUsers(ws: Workspace): Promise<SlackUser[]> {
	const state = stateOf(ws);
	await ensureLoaded(state);
	return state.users;
}

interface SendResult {
	recipient: string;
	ok: boolean;
}

export async function sendMessages(ws: Workspace, entries: { recipient: string; text: string }[], test: boolean): Promise<SendResult[]> {
	const state = stateOf(ws);
	await ensureLoaded(state);
	const results: SendResult[] = [];
	for (const entry of entries) {
		const channel = test ? state.testChannel : state.users.find((u) => u.realName === entry.recipient)?.id;
		if (!channel) {
			results.push({ recipient: entry.recipient, ok: false });
			continue;
		}
		try {
			const res = await state.client.chat.postMessage({ channel, text: entry.text });
			results.push({ recipient: entry.recipient, ok: Boolean(res.ok) });
		} catch {
			results.push({ recipient: entry.recipient, ok: false });
		}
	}
	return results;
}

// Abschlussmeldung nach dem Versand - Fehlerhinweis oder tageszeitabhängiger Glückwunsch, in
// lokaler Zeit (Europe/Berlin), wie im Original.
export function summarizeSend(results: SendResult[]): string {
	const sent = results.filter((r) => r.ok).length;
	const errors = results.filter((r) => !r.ok).map((r) => r.recipient);
	const time = new Intl.DateTimeFormat('de-DE', {
		hour: '2-digit',
		minute: '2-digit',
		second: '2-digit',
		hour12: false,
		timeZone: 'Europe/Berlin'
	}).format(new Date());

	if (errors.length > 0) {
		return `Es gab gerade ${time} einen Fehler beim Versenden von ${errors.length} Nachricht(en) (${errors.join(', ')}). Die übrigen ${sent} wurden versendet.`;
	}
	if (time > '23:00:00' || time < '06:00:00') {
		return `Herzlichen Glückwunsch, es wurden nun (${time}) ${sent} Nachrichten verschickt. Jetzt darfst du beruhigt ins Bett gehen :)`;
	}
	if (time > '20:00:00') {
		return `Herzlichen Glückwunsch, es wurden nun (${time}) ${sent} Nachrichten verschickt. Jetzt hast du dir ein Bier verdient.`;
	}
	return `Herzlichen Glückwunsch, es wurden nun (${time}) ${sent} Nachrichten verschickt.`;
}
