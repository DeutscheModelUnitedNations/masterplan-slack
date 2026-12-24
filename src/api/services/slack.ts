import {
	ErrorCode,
	retryPolicies,
	WebClient,
	type UsersListResponse,
	type WebClientOptions
} from '@slack/web-api';
import * as env from '$app/env/private';
import type { Person, SlackStatus, SlackUser, Workspace } from '#lib/types.ts';
import type { SlackMember } from '#lib/slackImport.ts';
import { esc } from '#lib/shuttleSlack.ts';

// Pro Workspace ein eigener Bot-Token und Test-Channel, unter einem eigenen Suffix
// (SLACK_TOKEN_<SUFFIX>, TEST_CHANNEL_<SUFFIX>). "MUN-SH" nutzt "MUNSH".
const ENV_SUFFIX = { MUNBW: 'MUNBW', 'MUN-SH': 'MUNSH', DMUN: 'DMUN' } as const satisfies Record<
	Workspace,
	string
>;

// Welcher Workspace gilt, entscheidet jede Anfrage selbst (aus dem Projekt der Veranstaltung) -
// es gibt keinen prozessweiten "aktuellen" Workspace mehr. Pro Workspace bleiben Client und
// Nutzerliste im Speicher.
interface WorkspaceState {
	client: WebClient;
	// Nur zum Verschicken
	poster: WebClient;
	testChannel: string;
	users: SlackUser[];
	// E-Mail (klein) -> Slack-ID, nur echte Konten; braucht den Scope users:read.email
	byEmail: Map<string, string>;
	// Alle Konten mit Bot-/Deaktiviert-Kennung, für den Import aus Slack (slackImport.ts)
	directory: Map<string, SlackMember>;
	teamId: string;
	loadedAt: number;
	refreshed: string | null;
	load: Promise<void> | null;
}
const states = new Map<Workspace, WorkspaceState>();

function stateOf(ws: Workspace): WorkspaceState {
	let state = states.get(ws);
	if (!state) {
		const suffix = ENV_SUFFIX[ws];
		// SLACK_API_URL nur für Tests gegen einen nachgebauten Slack-Server
		const connect = (options: WebClientOptions) =>
			new WebClient(env[`SLACK_TOKEN_${suffix}`] ?? '', {
				timeout: 15_000,
				...options,
				...(env.SLACK_API_URL ? { slackApiUrl: env.SLACK_API_URL } : {})
			});
		state = {
			// Der Standard versucht es bis zu 30 Minuten lang.
			client: connect({ retryConfig: retryPolicies.fiveRetriesInFiveMinutes }),
			// Ohne Wiederholen: Kam nur die Antwort nicht an, stünde die Nachricht sonst doppelt da. Bei zu vielen
			// Anfragen (429) wartet der Client trotzdem und schickt sie danach.
			poster: connect({ retryConfig: { retries: 0 } }),
			testChannel: env[`TEST_CHANNEL_${suffix}`] ?? '',
			users: [],
			byEmail: new Map(),
			directory: new Map(),
			teamId: '',
			loadedAt: 0,
			refreshed: null,
			load: null
		};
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
	state.teamId = (await state.client.auth.test()).team_id ?? '';
	const members: NonNullable<UsersListResponse['members']> = [];
	for await (const page of state.client.paginate('users.list', { limit: 1000 }))
		members.push(...((page as UsersListResponse).members ?? []));
	const named = members.filter((m) => !m.deleted && m.real_name);
	const count = new Map<string, number>();
	for (const m of named) count.set(m.real_name!, (count.get(m.real_name!) ?? 0) + 1);
	state.users = named.map((m) => ({
		id: m.id!,
		realName: m.real_name!,
		label:
			count.get(m.real_name!)! > 1 ? `${m.real_name} (${m.profile?.email ?? m.id})` : m.real_name!
	}));
	state.byEmail = new Map(
		// team_id: Gäste aus verbundenen Workspaces bestimmen ihre E-Mail selbst und zählen nicht.
		members.flatMap((m) =>
			m.id && !m.deleted && !m.is_bot && m.team_id === state.teamId && m.profile?.email
				? [[m.profile.email.toLowerCase(), m.id] as const]
				: []
		)
	);
	state.directory = new Map(
		members.flatMap((m) =>
			m.id
				? [
						[
							m.id,
							{
								id: m.id,
								name: m.real_name || m.profile?.display_name || m.name || '',
								// Gäste aus verbundenen Workspaces: Adresse nicht von hier, also keine
								email: m.team_id === state.teamId ? (m.profile?.email ?? null) : null,
								bot: !!m.is_bot || m.id === 'USLACKBOT',
								deleted: !!m.deleted
							}
						] as const
					]
				: []
		)
	);
	state.loadedAt = Date.now();
	state.refreshed = formatAge(new Date());
}

// Scheitert das Laden, versucht es die nächste Anfrage erneut.
function load(state: WorkspaceState) {
	return (state.load = refreshUsers(state).catch((e) => {
		console.error('[slack] Nutzerliste nicht geladen:', e instanceof Error ? e.message : e);
		state.load = null;
	}));
}
const ensureLoaded = (state: WorkspaceState) => state.load ?? load(state);

export async function getStatus(ws: Workspace): Promise<SlackStatus> {
	const state = stateOf(ws);
	await ensureLoaded(state);
	try {
		const auth = await state.client.auth.test();
		return {
			connected: true,
			team: (auth.team as string) ?? null,
			user: (auth.user as string) ?? null,
			age: state.refreshed,
			workspace: ws
		};
	} catch {
		return { connected: false, team: null, user: null, age: state.refreshed, workspace: ws };
	}
}

export async function refreshSlackData(ws: Workspace): Promise<SlackStatus> {
	const state = stateOf(ws);
	await load(state);
	return getStatus(ws);
}

export interface SlackChannel {
	id: string;
	name: string;
	private: boolean;
	members: number | null;
}

// Öffentliche Channels und private, in denen der Bot ist (mehr zeigt Slack nicht).
export async function listChannels(ws: Workspace): Promise<SlackChannel[]> {
	const out: SlackChannel[] = [];
	for await (const page of stateOf(ws).client.paginate('conversations.list', {
		types: 'public_channel,private_channel',
		exclude_archived: true,
		limit: 1000
	}))
		for (const c of (page as { channels?: Record<string, unknown>[] }).channels ?? [])
			out.push({
				id: c.id as string,
				name: c.name as string,
				private: !!c.is_private,
				members: typeof c.num_members === 'number' ? c.num_members : null
			});
	return out.sort((a, b) => a.name.localeCompare(b.name, 'de'));
}

/** Die Mitglieder eines Channels und das Verzeichnis aller Konten des Workspaces. */
export async function channelMembers(
	ws: Workspace,
	channel: string
): Promise<{ ids: string[]; directory: Map<string, SlackMember> }> {
	const state = stateOf(ws);
	await ensureLoaded(state);
	const ids: string[] = [];
	for await (const page of state.client.paginate('conversations.members', { channel, limit: 1000 }))
		ids.push(...((page as { members?: string[] }).members ?? []));
	return { ids, directory: state.directory };
}

export async function getUsers(ws: Workspace): Promise<SlackUser[]> {
	const state = stateOf(ws);
	await ensureLoaded(state);
	return state.users;
}

// ---- Für die automatischen Shuttle-Nachrichten (shuttleBot.ts) ----

export const slackClient = (ws: Workspace): WebClient => stateOf(ws).client;
export const testChannelOf = (ws: Workspace): string => stateOf(ws).testChannel;
export const signingSecret = (ws: Workspace): string =>
	env[`SLACK_SIGNING_SECRET_${ENV_SUFFIX[ws]}`] ?? '';
// Nur für Socket Mode (slackSocket.ts)
export const appToken = (ws: Workspace): string => env[`SLACK_APP_TOKEN_${ENV_SUFFIX[ws]}`] ?? '';
export const workspaceBySuffix = (suffix: string): Workspace | null =>
	(Object.keys(ENV_SUFFIX) as Workspace[]).find(
		(ws) => ENV_SUFFIX[ws].toLowerCase() === suffix.toLowerCase()
	) ?? null;

// Was für die automatischen Nachrichten in der Konfiguration fehlt.
export function missingConfig(ws: Workspace, mode: 'test' | 'live'): string[] {
	const suffix = ENV_SUFFIX[ws];
	const names = [
		`SLACK_TOKEN_${suffix}` as const,
		...(appToken(ws) ? [] : [`SLACK_SIGNING_SECRET_${suffix}` as const]),
		...(mode === 'test' ? [`TEST_CHANNEL_${suffix}` as const] : [])
	];
	return names.filter((n) => !env[n]);
}

// E-Mail -> Slack-ID. Fehlt eine der gesuchten Adressen, wird die Nutzerliste höchstens alle zehn
// Minuten neu geladen (neue Mitglieder, oder Slack war beim ersten Laden nicht erreichbar).
export async function slackIdsByEmail(
	ws: Workspace,
	wanted: string[] = []
): Promise<Map<string, string>> {
	const state = stateOf(ws);
	await ensureLoaded(state);
	if (Date.now() - state.loadedAt > 600_000 && wanted.some((e) => !state.byEmail.has(e))) {
		state.loadedAt = Date.now();
		await load(state);
	}
	return state.byEmail;
}

// Person -> Slack-ID, in derselben Reihenfolge wie beim Tagesplan (slackMatch): das gespeicherte Konto,
// sonst das zur E-Mail. Über den Namen wird hier nicht geraten.
export async function slackIdsOf(
	ws: Workspace,
	people: Pick<Person, 'id' | 'email' | 'slackId' | 'slackWorkspace'>[]
): Promise<{ ids: Map<number, string>; noEmails: boolean }> {
	const state = stateOf(ws);
	await ensureLoaded(state);
	const saved = (p: (typeof people)[number]) =>
		p.slackWorkspace === ws && state.users.some((u) => u.id === p.slackId) ? p.slackId : null;
	const byEmail = await slackIdsByEmail(
		ws,
		people.flatMap((p) => (p.email && !saved(p) ? [p.email] : []))
	);
	const ids = new Map<number, string>();
	for (const p of people) {
		const id = saved(p) ?? byEmail.get(p.email ?? '');
		if (id) ids.set(p.id, id);
	}
	return { ids, noEmails: !byEmail.size };
}

// Absender je Art der Nachricht: Agenda schickt Geplantes (Tagespläne), Ping was unterwegs passiert
// (Fahrten, Erinnerungen, Orga-Meldungen). Name und Bild pro Nachricht brauchen den Scope
// chat:write.customize; fehlt er, schreibt die App wie bisher unter eigenem Namen. Das Bild lädt
// Slack aus dem DMUN-CDN (Repo cdn-container), das geht auch ohne öffentliche Adresse der App.
export type Mascot = 'agenda' | 'ping';
const MASCOT_NAME: Record<Mascot, string> = { agenda: 'Agenda (TMK-Bot)', ping: 'Ping (TMK-Bot)' };
const withoutCustomize = new Set<Workspace>();

export async function postAs(
	ws: Workspace,
	who: Mascot,
	args: Record<string, unknown> & { channel: string }
): Promise<{ ok?: boolean; channel?: string; ts?: string }> {
	const client = stateOf(ws).poster;
	if (!withoutCustomize.has(ws)) {
		try {
			return await client.chat.postMessage({
				...args,
				username: MASCOT_NAME[who],
				icon_url: `https://cdn.dmun.de/cdn/maskottchen/${who}-kopf.png`
			} as never);
		} catch (e) {
			if ((e as { data?: { error?: string } }).data?.error !== 'missing_scope') throw e;
			withoutCustomize.add(ws);
			console.warn(`[slack] ${ws}: Scope chat:write.customize fehlt, sende ohne Agenda/Ping.`);
		}
	}
	return client.chat.postMessage(args as never);
}

// Slack hat die Anfrage sicher abgelehnt (im Gegensatz zu: keine Antwort erhalten).
export const isRejected = (e: unknown) =>
	(e as { code?: string } | null)?.code === ErrorCode.PlatformError;

// Wer hat geklickt? Nur die im Workspace hinterlegte E-Mail zählt, nie der Name.
export async function emailOfSlackUser(ws: Workspace, userId: string): Promise<string | null> {
	const known = [...(await slackIdsByEmail(ws))].find(([, id]) => id === userId)?.[0];
	if (known) return known;
	const { user } = await slackClient(ws).users.info({ user: userId });
	return user && !user.deleted && !user.is_bot && user.team_id === stateOf(ws).teamId
		? (user.profile?.email?.toLowerCase() ?? null)
		: null;
}

export interface SendResult {
	personId?: number | null;
	recipient: string;
	ok: boolean;
}

// onSent läuft nach jeder angenommenen Nachricht, damit ein Abbruch mittendrin nichts Falsches vermerkt.
export async function sendMessages<
	E extends {
		recipient: string;
		slackId?: string | null;
		text: string;
		personId?: number | null;
		// Nur für den Test: wem die Nachricht gälte und ob das Slack-Konto bestätigt ist
		personName?: string;
		confirmed?: boolean | null;
	}
>(
	ws: Workspace,
	entries: E[],
	test: boolean,
	onSent: (entry: E) => Promise<void> = async () => {}
): Promise<SendResult[]> {
	const state = stateOf(ws);
	await ensureLoaded(state);
	const userOf = (entry: E) => state.users.find((u) => u.id === entry.slackId);
	// Test: eine Nachricht im Test-Channel, die Pläne als Antworten im Thread - so sieht man, dass
	// im echten Betrieb jede Person ihre eigene bekäme.
	let thread: string | undefined;
	if (test && state.testChannel) {
		const reachable = entries.filter(userOf).length;
		const missing = entries.length - reachable;
		try {
			thread = (
				await postAs(ws, 'agenda', {
					channel: state.testChannel,
					text:
						`:test_tube: Test: Im echten Betrieb bekämen diese Nachricht ${reachable} ${reachable === 1 ? 'Person' : 'Personen'}, jede ihre eigene. Hier stehen sie im Thread.` +
						(missing
							? ` ${missing} ${missing === 1 ? 'weitere hat' : 'weitere haben'} kein Slack-Konto und ${missing === 1 ? 'bekäme' : 'bekämen'} nichts.`
							: '')
				})
			).ts;
		} catch {
			thread = undefined;
		}
		if (!thread)
			return entries.map((e) => ({ personId: e.personId, recipient: e.recipient, ok: false }));
	}
	const results: SendResult[] = [];
	for (const entry of entries) {
		const channel = test ? state.testChannel : userOf(entry)?.id;
		if (!channel) {
			results.push({ personId: entry.personId, recipient: entry.recipient, ok: false });
			continue;
		}
		const user = userOf(entry);
		const to = entry.personName ?? entry.recipient;
		const text = thread
			? `:envelope: *An ${esc(to)}* → ${user ? `Slack: ${esc(user.label)} (${entry.confirmed ? 'bestätigt' : 'unsicher'})` : 'kein Slack-Konto, bekäme nichts'}\n\n${esc(entry.text)}`
			: // Titel wie „<!channel>“ bleiben Text
				esc(entry.text);
		try {
			const res = await postAs(ws, 'agenda', { channel, text, thread_ts: thread });
			results.push({ personId: entry.personId, recipient: entry.recipient, ok: Boolean(res.ok) });
			if (res.ok)
				await onSent(entry).catch((e) =>
					console.error('[slack] Stand nicht vermerkt:', e instanceof Error ? e.message : e)
				);
		} catch {
			results.push({ personId: entry.personId, recipient: entry.recipient, ok: false });
		}
	}
	return results;
}

// Abschlussmeldung nach dem Versand - Fehlerhinweis oder tageszeitabhängiger Glückwunsch, in
// lokaler Zeit (Europe/Berlin), wie im Original.
const messages = (n: number) => `${n} ${n === 1 ? 'Nachricht' : 'Nachrichten'}`;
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
		return `Es gab gerade ${time} einen Fehler beim Versenden von ${messages(errors.length)} (${errors.join(', ')}). ${sent === 1 ? 'Die übrige wurde' : `Die übrigen ${sent} wurden`} versendet.`;
	}
	if (time > '23:00:00' || time < '06:00:00') {
		return `Herzlichen Glückwunsch, es ${sent === 1 ? 'wurde' : 'wurden'} nun (${time}) ${messages(sent)} verschickt. Jetzt darfst du beruhigt ins Bett gehen :)`;
	}
	if (time > '20:00:00') {
		return `Herzlichen Glückwunsch, es ${sent === 1 ? 'wurde' : 'wurden'} nun (${time}) ${messages(sent)} verschickt. Jetzt hast du dir ein Bier verdient.`;
	}
	return `Herzlichen Glückwunsch, es ${sent === 1 ? 'wurde' : 'wurden'} nun (${time}) ${messages(sent)} verschickt.`;
}
