// Prüft den MCP-Server (/mcp) und seine Anmeldung gegen den laufenden Dev-Server (bun run dev:oidc):
//   bun --env-file=.env.oidc scripts/check-mcp.ts [http://localhost:8888]
// Legt eigene Testdaten im Jahrgang 2092 an und räumt danach auf. Braucht MCP_SECRET (.env.oidc).
import { createHash, randomBytes } from 'node:crypto';
import { SQL } from 'bun';
import {
	ADMIN,
	BASE,
	check,
	failed,
	gql,
	login,
	must,
	request,
	type Session
} from './devSession.ts';

const REDIRECT = 'http://localhost:9/callback';

const admin = await login(ADMIN);
const created = { events: [] as number[], roles: [] as number[] };

async function json(res: Response) {
	return res.json().catch(() => null);
}

async function register(redirect_uris: string[]) {
	const res = await fetch(`${BASE}/mcp/register`, {
		method: 'POST',
		headers: { 'content-type': 'application/json' },
		body: JSON.stringify({ client_name: 'Check-Assistent', redirect_uris })
	});
	return { status: res.status, body: await json(res) };
}

function pkce() {
	const verifier = randomBytes(32).toString('base64url');
	return { verifier, challenge: createHash('sha256').update(verifier).digest('base64url') };
}

function authorizeUrl(clientId: string, challenge: string, extra: Record<string, string> = {}) {
	const q = new URLSearchParams({
		response_type: 'code',
		client_id: clientId,
		redirect_uri: REDIRECT,
		code_challenge: challenge,
		code_challenge_method: 'S256',
		state: 'xyz',
		...extra
	});
	return `${BASE}/mcp/authorize?${q}`;
}

// Zustimmen (oder ablehnen) wie im Browser; liefert die Weiterleitung zurück zum Client.
async function decide(s: Session, url: string, decision: 'allow' | 'deny') {
	const res = await request(s, url, {
		method: 'POST',
		headers: {
			'content-type': 'application/x-www-form-urlencoded',
			accept: 'text/html',
			origin: BASE
		},
		body: new URLSearchParams({ decision })
	});
	const location = res.headers.get('location');
	return location ? new URL(location) : null;
}

async function token(params: Record<string, string>) {
	const res = await fetch(`${BASE}/mcp/token`, {
		method: 'POST',
		headers: { 'content-type': 'application/x-www-form-urlencoded' },
		body: new URLSearchParams(params)
	});
	return { status: res.status, body: await json(res) };
}

// Vollständige Anmeldung: registrieren, zustimmen, Code eintauschen.
async function connect(s: Session) {
	const { body: client } = await register([REDIRECT]);
	const { verifier, challenge } = pkce();
	const back = await decide(s, authorizeUrl(client.client_id, challenge), 'allow');
	const code = back?.searchParams.get('code') ?? '';
	const { body } = await token({
		grant_type: 'authorization_code',
		code,
		client_id: client.client_id,
		redirect_uri: REDIRECT,
		code_verifier: verifier
	});
	return {
		clientId: client.client_id as string,
		...(body as { access_token: string; refresh_token: string })
	};
}

let rpcId = 0;
async function mcp(
	accessToken: string | null,
	method: string,
	params: Record<string, unknown> = {}
) {
	const res = await fetch(`${BASE}/mcp`, {
		method: 'POST',
		headers: {
			'content-type': 'application/json',
			accept: 'application/json, text/event-stream',
			...(accessToken ? { authorization: `Bearer ${accessToken}` } : {})
		},
		body: JSON.stringify({ jsonrpc: '2.0', id: ++rpcId, method, params })
	});
	const raw = await res.text();
	let body: any = null;
	// Der zustandslose Weg antwortet als SSE-Stream: die data-Zeile ist die JSON-RPC-Antwort.
	const payload = res.headers.get('content-type')?.includes('event-stream')
		? (raw
				.split('\n')
				.find((l) => l.startsWith('data:'))
				?.slice(5) ?? '')
		: raw;
	try {
		body = JSON.parse(payload);
	} catch {
		/* kein JSON */
	}
	return { status: res.status, headers: res.headers, body };
}

/** Ruft ein Tool auf; liefert die geparste Antwort, isError und den Rohtext. */
export async function tool(accessToken: string, name: string, args: Record<string, unknown> = {}) {
	const { body } = await mcp(accessToken, 'tools/call', { name, arguments: args });
	const text: string = body?.result?.content?.[0]?.text ?? JSON.stringify(body?.error ?? body);
	let value: any = null;
	try {
		value = JSON.parse(text);
	} catch {
		/* Meldung statt JSON */
	}
	return { isError: !!body?.result?.isError || !!body?.error, value, text };
}

try {
	// ---- Testdaten: DMUN 2092 (Konferenz + VBT), MUNBW 2092 ----
	const event = async (project: string, kind: string) => {
		const { createEvent } = await must(
			admin,
			`mutation($p: String!, $k: String!) { createEvent(project: $p, year: 2092, kind: $k) { id editionId } }`,
			{ p: project, k: kind }
		);
		created.events.push(createEvent.id);
		return createEvent as { id: number; editionId: number };
	};
	const role = async (name: string, permissions: string[]) => {
		const { createRole } = await must(
			admin,
			`mutation($n: String!, $p: [String!]!) { createRole(name: $n, permissions: $p) { id } }`,
			{ n: name, p: permissions }
		);
		created.roles.push(createRole.id);
		return createRole.id as number;
	};
	const assign = (email: string, roleId: number, editionId: number | null) =>
		must(
			admin,
			`mutation($e: String!, $r: Int!, $ed: Int) { createRoleAssignment(email: $e, roleId: $r, editionId: $ed) { id } }`,
			{ e: email, r: roleId, ed: editionId }
		);

	const dmun = await event('dmun', 'konferenz');
	const dmunVbt = await event('dmun', 'vbt');
	const munbw = await event('munbw', 'konferenz');
	const aiPlanner = await role('Check KI Planung', ['ai.use', 'schedule.edit', 'people.read']);
	const plannerOnly = await role('Check Planung ohne KI', ['schedule.edit']);
	await assign('check.ai@example.invalid', aiPlanner, dmun.editionId);
	await assign('check.ai@example.invalid', plannerOnly, munbw.editionId);
	await assign('check.noai@example.invalid', plannerOnly, dmun.editionId);
	const peopleOnly = await role('Check Personen ohne KI', ['people.read']);
	await assign('check.noai@example.invalid', peopleOnly, munbw.editionId);

	// ---- Metadaten und 401 ----
	const prm = await json(await fetch(`${BASE}/.well-known/oauth-protected-resource/mcp`));
	check(
		'Metadaten: Ressource und Anmeldeserver',
		prm?.resource === `${BASE}/mcp` && prm?.authorization_servers?.[0] === BASE,
		prm
	);
	const asm = await json(await fetch(`${BASE}/.well-known/oauth-authorization-server`));
	check(
		'Metadaten: Endpunkte, nur PKCE S256',
		asm?.token_endpoint === `${BASE}/mcp/token` &&
			asm?.code_challenge_methods_supported?.join() === 'S256',
		asm
	);
	const anon = await mcp(null, 'tools/list');
	check(
		'ohne Token: 401 mit resource_metadata',
		anon.status === 401 &&
			(anon.headers.get('www-authenticate') ?? '').includes('oauth-protected-resource/mcp'),
		anon.status
	);
	check('falsches Token: 401', (await mcp('abc.def.ghi', 'tools/list')).status === 401);

	// ---- Registrierung ----
	check(
		'Registrierung: fremde http-Adresse wird abgelehnt',
		(await register(['http://evil.example/cb'])).status === 400
	);
	check(
		'Registrierung: javascript: wird abgelehnt',
		(await register(['javascript:alert(1)'])).status === 400
	);
	// Aufräumen: ein Client ohne Zustimmung, älter als ein Tag, verschwindet bei der nächsten Registrierung.
	const pg = new SQL(process.env.DATABASE_URL!);
	await pg`insert into mcp_clients (id, name, redirect_uris, created_at) values ('check-stale', 'Check alt', ${'{http://localhost/cb}'}, now() - interval '2 days')`;
	const { status: regStatus, body: client } = await register([REDIRECT]);
	const staleClient = await pg`select 1 from mcp_clients where id = 'check-stale'`;
	check(
		'Registrierung: alte Clients ohne Zustimmung werden aufgeräumt',
		staleClient.length === 0,
		staleClient
	);
	await pg.end();
	check(
		'Registrierung: localhost geht',
		regStatus === 201 && typeof client?.client_id === 'string',
		client
	);

	// ---- Zustimmung ----
	const ai = await login('check.ai@example.invalid');
	const { verifier, challenge } = pkce();
	const page = await request(ai, authorizeUrl(client.client_id, challenge));
	const html = await page.text();
	check(
		'Zustimmung: Seite nennt Client und nur Jahrgänge mit ai.use',
		page.status === 200 &&
			html.includes('Check-Assistent') &&
			html.includes('DMUN 2092') &&
			!html.includes('MUNBW 2092'),
		page.status
	);
	const wrongRedirect = await request(
		ai,
		authorizeUrl(client.client_id, challenge, { redirect_uri: 'https://evil.example/cb' })
	);
	check(
		'Zustimmung: fremde Rücksprungadresse wird nicht angesprungen',
		wrongRedirect.status === 200 &&
			!wrongRedirect.headers.get('location') &&
			(await wrongRedirect.text()).includes('Rücksprungadresse')
	);
	const noPkce = await request(
		ai,
		authorizeUrl(client.client_id, challenge, { code_challenge_method: 'plain' })
	);
	check(
		'Zustimmung: ohne S256 zurück mit Fehler',
		(noPkce.headers.get('location') ?? '').includes('error=invalid_request'),
		noPkce.headers.get('location')
	);
	const anonPage = await fetch(authorizeUrl(client.client_id, challenge), { redirect: 'manual' });
	check(
		'Zustimmung: ohne Sitzung zum Login',
		anonPage.status >= 300 &&
			anonPage.status < 400 &&
			(anonPage.headers.get('location') ?? '').startsWith('/login'),
		anonPage.status
	);
	const crossSite = await request(ai, authorizeUrl(client.client_id, challenge), {
		method: 'POST',
		headers: {
			'content-type': 'application/x-www-form-urlencoded',
			origin: 'https://evil.example'
		},
		body: 'decision=allow'
	});
	check('Zustimmung: fremde Seite kann nicht zustimmen', crossSite.status === 403);
	const denied = await decide(ai, authorizeUrl(client.client_id, challenge), 'deny');
	check(
		'Zustimmung: Abbrechen meldet access_denied mit state',
		denied?.searchParams.get('error') === 'access_denied' &&
			denied.searchParams.get('state') === 'xyz',
		denied?.href
	);

	const framed = await request(ai, authorizeUrl(client.client_id, challenge));
	check(
		'Zustimmung: nicht in fremde Rahmen einbettbar',
		framed.headers.get('x-frame-options') === 'DENY' &&
			!!framed.headers.get('content-security-policy')?.includes("frame-ancestors 'none'"),
		Object.fromEntries(framed.headers)
	);
	const noai = await login('check.noai@example.invalid');
	const noaiPage = await (await request(noai, authorizeUrl(client.client_id, challenge))).text();
	check('Zustimmung: ohne ai.use nur Hinweis', noaiPage.includes('in keinem Jahrgang'));
	const noaiBack = await decide(noai, authorizeUrl(client.client_id, challenge), 'allow');
	check(
		'Zustimmung: ohne ai.use gibt es keinen Code',
		noaiBack?.searchParams.get('error') === 'access_denied' && !noaiBack.searchParams.get('code'),
		noaiBack?.href
	);

	// ---- Token ----
	const back = await decide(ai, authorizeUrl(client.client_id, challenge), 'allow');
	const code = back?.searchParams.get('code') ?? '';
	check(
		'Zustimmung: Code mit state zurück',
		!!code && back?.searchParams.get('state') === 'xyz',
		back?.href
	);
	const badVerifier = await token({
		grant_type: 'authorization_code',
		code,
		client_id: client.client_id,
		redirect_uri: REDIRECT,
		code_verifier: pkce().verifier
	});
	check(
		'Token: falscher PKCE-Verifier wird abgelehnt',
		badVerifier.status === 400 && badVerifier.body?.error === 'invalid_grant',
		badVerifier.body
	);
	const reused = await token({
		grant_type: 'authorization_code',
		code,
		client_id: client.client_id,
		redirect_uri: REDIRECT,
		code_verifier: verifier
	});
	check('Token: Code gilt nach einem Fehlversuch nicht mehr', reused.status === 400, reused.body);

	const conn = await connect(ai);
	check('Token: Access- und Refresh-Token', !!conn.access_token && !!conn.refresh_token);
	const refreshed = await token({
		grant_type: 'refresh_token',
		refresh_token: conn.refresh_token,
		client_id: conn.clientId
	});
	check(
		'Refresh: neue Tokens',
		refreshed.status === 200 && refreshed.body.refresh_token !== conn.refresh_token,
		refreshed.body
	);
	const stale = await token({
		grant_type: 'refresh_token',
		refresh_token: conn.refresh_token,
		client_id: conn.clientId
	});
	check('Refresh: altes Refresh-Token gilt nicht mehr', stale.status === 400, stale.body);
	const otherClient = await token({
		grant_type: 'refresh_token',
		refresh_token: refreshed.body.refresh_token,
		client_id: client.client_id
	});
	check('Refresh: nur für den eigenen Client', otherClient.status === 400, otherClient.body);
	const access = refreshed.body.access_token as string;

	// ---- whoami ----
	const me = await tool(access, 'whoami');
	const eventIds = (me.value?.events ?? [])
		.map((e: { eventId: number }) => e.eventId)
		.sort((a: number, b: number) => a - b);
	check(
		'whoami: genau die Veranstaltungen mit ai.use',
		JSON.stringify(eventIds) === JSON.stringify([dmun.id, dmunVbt.id].sort((a, b) => a - b)),
		me.value ?? me.text
	);
	const perms: string[] = me.value?.events?.[0]?.permissions ?? [];
	check(
		'whoami: Rechte dort',
		perms.includes('schedule.edit') && perms.includes('ai.use') && !perms.includes('roles.manage'),
		perms
	);

	await mcpChecks({
		access,
		ai,
		dmun,
		dmunVbt,
		munbw,
		conn: { ...conn, access_token: access, refresh_token: refreshed.body.refresh_token }
	});
} finally {
	for (const id of created.events)
		await gql(admin, `mutation($id: Int!) { deleteEvent(id: $id) }`, { id });
	for (const id of created.roles)
		await gql(admin, `mutation($id: Int!) { deleteRole(id: $id) }`, { id });
}

type Ctx = {
	access: string;
	ai: Session;
	dmun: { id: number; editionId: number };
	dmunVbt: { id: number };
	munbw: { id: number };
	conn: { clientId: string; access_token: string; refresh_token: string };
};

async function mcpChecks(c: Ctx) {
	await connectionChecks(c);
	await readChecks(c);
	await changeChecks(c);
}

// ---- Ändern: nur freigegebene Mutationen, im Jahrgang, mit Vorschau wo nötig ----
async function changeChecks({ access, ai, dmun, dmunVbt, munbw }: Ctx) {
	const { body } = await mcp(access, 'tools/list');
	const tools = (body?.result?.tools ?? []) as {
		name: string;
		inputSchema: { properties: Record<string, unknown> };
	}[];
	const names = new Set(tools.map((t) => t.name));
	const expected = [
		'createDay',
		'createItem',
		'updateItem',
		'deleteItem',
		'setDayPlanning',
		'setPresences',
		'createGroup',
		'setGroupMember',
		'createLocation',
		'createVehicle',
		'setShuttleSlack',
		'send_day_plans',
		'graphql_query'
	];
	check(
		'Tools: die freigegebenen sind da',
		expected.every((n) => names.has(n)),
		expected.filter((n) => !names.has(n))
	);
	const forbidden = [
		'createPerson',
		'updatePerson',
		'deletePerson',
		'mergePerson',
		'createRole',
		'createRoleAssignment',
		'deleteEvent',
		'createEvent',
		'sendMessages',
		'importMasterplan',
		'revokeAiConnection',
		'createCalendarLink'
	];
	check(
		'Tools: Personen, Rollen, Import, Rohversand fehlen',
		forbidden.every((n) => !names.has(n)),
		forbidden.filter((n) => names.has(n))
	);
	check(
		'Tools: updateItem ohne base',
		!('base' in (tools.find((t) => t.name === 'updateItem')?.inputSchema.properties ?? {}))
	);

	const created = await tool(access, 'createDay', {
		eventId: dmun.id,
		label: 'KI-Testtag',
		date: '2092-03-10'
	});
	check(
		'Ändern: Tag anlegen',
		!created.isError && created.value?.label === 'KI-Testtag',
		created.text
	);
	const dayId = created.value?.id as number;
	const { createDay: foreignDay } = await must(
		admin,
		`mutation($e: Int!) { createDay(eventId: $e, label: "Check fremder Tag") { id } }`,
		{ e: munbw.id }
	);
	check(
		'Ändern: Tag eines anderen Jahrgangs nicht löschbar, trotz schedule.edit dort',
		(await tool(access, 'deleteDay', { eventId: dmun.id, id: foreignDay.id })).isError
	);
	check(
		'Ändern: ohne people.edit keine Anwesenheit',
		(await tool(access, 'setPresences', { eventId: dmun.id, personIds: [1], presences: [] }))
			.isError
	);
	check(
		'Ändern: unbekanntes Argument (Name) wird abgelehnt',
		(await tool(access, 'createGroup', { eventId: dmun.id, name: 'x', email: 'a@b.c' })).isError
	);

	await tool(access, 'setDayPlanning', { eventId: dmun.id, id: dayId, planning: true });
	const planning = async () =>
		(
			await must(admin, `query($e: Int!) { days(eventId: $e) { id planning } }`, { e: dmun.id })
		).days.find((d: { id: number }) => d.id === dayId)?.planning;
	check('Vorschau: Planungsmodus einschalten geht direkt', (await planning()) === true);
	// ---- Freigabe: was Teilnehmende erreicht, passiert erst nach dem Klick in TMK-Bot ----
	const makeVisible = () =>
		tool(access, 'setDayPlanning', { eventId: dmun.id, id: dayId, planning: false });
	const asked = await makeVisible();
	const approvalId: string = asked.value?.approvalId;
	check(
		'Freigabe: ausschalten erreicht Teilnehmende, nur Link, nichts geändert',
		asked.value?.pending === true &&
			String(asked.value?.approvalUrl).endsWith(`/freigabe/${approvalId}`) &&
			(await planning()) === true,
		asked.text
	);
	const selfConfirm = await tool(access, 'setDayPlanning', {
		eventId: dmun.id,
		id: dayId,
		planning: false,
		confirm: true
	});
	check(
		'Freigabe: confirm vom Assistenten gibt es nicht mehr',
		selfConfirm.isError && (await planning()) === true,
		selfConfirm.text
	);
	const status = async (id: string) =>
		(await tool(access, 'approval_status', { eventId: dmun.id, approvalId: id })).value?.status;
	check('Freigabe: Status offen', (await status(approvalId)) === 'pending');

	const approvalPage = (id: string) => `${BASE}/freigabe/${id}`;
	const press = (sess: Session, id: string, action: 'approve' | 'reject') =>
		request(sess, `${approvalPage(id)}?/${action}`, {
			method: 'POST',
			headers: {
				'content-type': 'application/x-www-form-urlencoded',
				accept: 'text/html',
				origin: BASE
			},
			body: ''
		});
	const stranger = await login('check.noai@example.invalid');
	check(
		'Freigabe: andere Person sieht die Anfrage nicht und kann sie nicht freigeben',
		(await request(stranger, approvalPage(approvalId))).status === 404 &&
			(await press(stranger, approvalId, 'approve')).status === 404 &&
			(await planning()) === true
	);
	const crossSite = await request(ai, `${approvalPage(approvalId)}?/approve`, {
		method: 'POST',
		headers: {
			'content-type': 'application/x-www-form-urlencoded',
			origin: 'https://evil.example'
		},
		body: ''
	});
	check(
		'Freigabe: fremde Seite kann nicht freigeben',
		crossSite.status === 403 && (await planning()) === true,
		crossSite.status
	);
	const shown = await request(ai, approvalPage(approvalId));
	check(
		'Freigabe: Seite zeigt, was passiert',
		shown.status === 200 && (await shown.text()).includes('für Teilnehmende sichtbar machen')
	);
	const approved = await press(ai, approvalId, 'approve');
	check(
		'Freigabe: nach dem Klick ausgeführt',
		approved.status < 400 &&
			(await planning()) === false &&
			(await status(approvalId)) === 'approved',
		approved.status
	);
	check('Freigabe: geht nur einmal', (await press(ai, approvalId, 'approve')).status === 409);

	await tool(access, 'setDayPlanning', { eventId: dmun.id, id: dayId, planning: true });
	const second = (await makeVisible()).value?.approvalId as string;
	const rejected = await press(ai, second, 'reject');
	check(
		'Freigabe: abgelehnt bleibt alles, wie es war',
		rejected.status < 400 && (await planning()) === true && (await status(second)) === 'rejected'
	);
	check(
		'Freigabe: Status nur für die eigene Veranstaltung',
		(await tool(access, 'approval_status', { eventId: dmunVbt.id, approvalId })).isError
	);
	const live = await tool(access, 'send_day_plans', { eventId: dmun.id, dayId, live: true });
	check('Versand: echt ohne slack.send_live verweigert', live.isError, live.text);
	check(
		'Versand: auch Test ohne slack.send_test verweigert',
		(await tool(access, 'send_day_plans', { eventId: dmun.id, dayId })).isError
	);

	// Eingeteilt in einem Shuttle eines anderen Jahrgangs: in der App darf check.ai es abhaken, der Assistent nicht.
	const loc = async (name: string) =>
		(
			await must(
				admin,
				`mutation($e: Int!, $n: String!) { createLocation(eventId: $e, name: $n) { id } }`,
				{ e: munbw.id, n: name }
			)
		).createLocation.id as number;
	const { createPerson: rider } = await must(
		admin,
		`mutation($e: Int!) { createPerson(eventId: $e, name: "Check Mitfahrend", email: "check.ai@example.invalid") { id } }`,
		{ e: munbw.id }
	);
	const { createDay: munbwDay } = await must(
		admin,
		`mutation($e: Int!) { createDay(eventId: $e, label: "Check Shuttle-Tag") { id } }`,
		{ e: munbw.id }
	);
	const [shuttle] = (
		await must(
			admin,
			`mutation($d: [Int!]!, $p: [ItemPerson!]) { createItem(dayIds: $d, people: $p, title: "Check-Shuttle", time: "08:00", fromLocationId: ${await loc('Check Start')}, locationId: ${await loc('Check Ziel')}) }`,
			{ d: [munbwDay.id], p: [{ id: rider.id }] }
		)
	).createItem as number[];
	const delay = `mutation($i: Int!) { setShuttleDelay(itemId: $i, minutes: 5) }`;
	check(
		'Shuttle: in der App als Mitfahrende*r erlaubt',
		!(await gql(ai, delay, { i: shuttle })).errors
	);
	const viaAi = await tool(access, 'setShuttleDelay', {
		eventId: dmun.id,
		itemId: shuttle,
		minutes: 5
	});
	check(
		'Shuttle: Assistent kann ein eingeteiltes Shuttle eines anderen Jahrgangs nicht ändern',
		viaAi.isError,
		viaAi.text
	);
	const peek = await tool(access, 'graphql_query', {
		eventId: dmun.id,
		query: `query($i: Int!) { shuttlePeople(itemId: $i) }`,
		variables: { i: shuttle }
	});
	check('Shuttle: und nicht lesen', peek.isError, peek.text);

	const log = ((await gql(ai, `query($e: Int!) { aiCalls(eventId: $e) }`, { e: dmun.id })).data
		?.aiCalls ?? []) as { tool: string; arguments: Record<string, unknown> }[];
	check(
		'Protokoll: Änderungen mit Argumenten, Freigabe vermerkt',
		log.some((l) => l.tool === 'createDay' && l.arguments.label === 'KI-Testtag') &&
			log.some((l) => l.tool === 'setDayPlanning' && l.arguments.approval === approvalId),
		log.slice(0, 4)
	);
}

// ---- Lesen: geschwärzt, auf den Jahrgang beschränkt, protokolliert ----
async function readChecks({ access, ai, dmun, dmunVbt, munbw }: Ctx) {
	const { createPerson: annaRow } = await must(
		admin,
		`mutation($e: Int!) { createPerson(eventId: $e, name: "Check Anna Maria Müller", email: "check.anna@example.invalid") { id alias } }`,
		{ e: dmun.id }
	);
	await must(
		admin,
		`mutation($e: Int!) { createPerson(eventId: $e, name: "Check Fremd Person") { id } }`,
		{ e: munbw.id }
	);
	const q = (eventId: number, query: string, variables?: Record<string, unknown>) =>
		tool(access, 'graphql_query', { eventId, query, ...(variables ? { variables } : {}) });

	const people = await q(dmunVbt.id, `query($e: Int!) { people(eventId: $e) { id name email } }`, {
		e: dmun.id
	});
	const anna = people.value?.people?.find((p: { id: number }) => p.id === annaRow.id);
	check(
		'Lesen: Name als Pseudonym, wie in der App',
		/^C\S+ M\S+( \d+)?$/.test(anna?.name) && anna?.name === annaRow.alias,
		people.value ?? people.text
	);
	check('Lesen: E-Mail geschwärzt', anna?.email === '[redacted]', anna);
	check(
		'Lesen: nirgends der volle Name oder die E-Mail',
		!people.text.includes('Müller') && !people.text.includes('@example')
	);
	const { createDay: nameDay } = await must(
		admin,
		`mutation($e: Int!) { createDay(eventId: $e, label: "Check Namens-Tag") { id } }`,
		{ e: dmun.id }
	);
	await must(
		admin,
		`mutation($d: [Int!]!, $p: [ItemPerson!]) { createItem(dayIds: $d, people: $p, title: "Abholung Check Anna Maria Müller", time: "09:00") }`,
		{ d: [nameDay.id], p: [{ id: annaRow.id }] }
	);
	const appAlias = async (s: Session, eventId: number) =>
		((await gql(s, `query($e: Int!) { people(eventId: $e) { id alias } }`, { e: eventId })).data
			?.people ?? []) as { id: number; alias: string | null }[];
	check(
		'App: KI-Name mit „nutzen“',
		(await appAlias(ai, dmun.id)).find((p) => p.id === annaRow.id)?.alias === annaRow.alias
	);
	const without = await appAlias(await login('check.noai@example.invalid'), munbw.id);
	check(
		'App: ohne „nutzen“ kein KI-Name',
		without.length > 0 && without.every((p) => p.alias === null),
		without
	);
	const titles = await q(dmun.id, `query($d: Int!) { items(dayId: $d) { title } }`, {
		d: nameDay.id
	});
	check(
		'Lesen: Namen im Titel als Pseudonym',
		titles.text.includes(`Abholung ${annaRow.alias}`) && !titles.text.includes('Müller'),
		titles.value ?? titles.text
	);
	const foreign = await q(dmun.id, `query($e: Int!) { people(eventId: $e) { id } }`, {
		e: munbw.id
	});
	check(
		'Lesen: anderer Jahrgang ist leer, obwohl die Person dort Rechte hat',
		!foreign.isError && foreign.value?.people?.length === 0,
		foreign.value ?? foreign.text
	);
	check(
		'Lesen: Veranstaltung ohne ai.use wird abgelehnt',
		(await q(munbw.id, `{ events { id } }`)).isError
	);
	const evs = await q(dmun.id, `{ events { id } }`);
	check(
		'Lesen: nur Veranstaltungen des Jahrgangs',
		JSON.stringify((evs.value?.events ?? []).map((e: { id: number }) => e.id).sort()) ===
			JSON.stringify([dmun.id, dmunVbt.id].sort()),
		evs.value ?? evs.text
	);
	check(
		'Lesen: Rollen ohne roles.manage leer',
		((await q(dmun.id, `{ roles { id name } }`)).value?.roles ?? []).length === 0
	);
	check(
		'Lesen: keine Mutation über graphql_query',
		(
			await q(dmun.id, `mutation($e: Int!) { createDay(eventId: $e, label: "x") { id } }`, {
				e: dmun.id
			})
		).isError
	);
	const byName = await q(
		dmun.id,
		`{ editions { people(where: { name: { ilike: "%Müller%" } }) { id } } }`
	);
	check(
		'Lesen: Filtern nach Namen abgelehnt',
		byName.isError && byName.text.includes('name'),
		byName.text
	);
	const byEmail = await q(
		dmun.id,
		`query($w: PeopleWhereInputArgument) { editions { people(where: $w) { id } } }`,
		{ w: { email: { eq: 'check.anna@example.invalid' } } }
	);
	check('Lesen: Filtern nach E-Mail über Variablen abgelehnt', byEmail.isError, byEmail.text);
	const byDefault = await q(
		dmun.id,
		`query($w: PeopleWhereInputArgument = { email: { eq: "check.anna@example.invalid" } }) { editions { people(where: $w) { id } } }`
	);
	check(
		'Lesen: Filtern nach E-Mail über Standardwert abgelehnt',
		byDefault.isError,
		byDefault.text
	);
	const byId = await q(
		dmun.id,
		`{ editions { people(where: { noDriving: { eq: false } }) { id } } }`
	);
	check('Lesen: Filtern nach anderem geht', !byId.isError, byId.text);
	const schemaText = (await tool(access, 'graphql_schema', { type: 'People' })).text;
	check(
		'Schema: geschwärzte Felder markiert',
		/email: String \[redacted\]/.test(schemaText) && /name: String! \[pseudonym\]/.test(schemaText),
		schemaText
	);

	const log = ((await gql(ai, `query($e: Int!) { aiCalls(eventId: $e) }`, { e: dmun.id })).data
		?.aiCalls ?? []) as { tool: string; outcome: string; arguments: { query?: string } }[];
	check(
		'Protokoll: Aufrufe stehen drin, mit Ergebnis',
		log.some((l) => l.tool === 'graphql_query' && l.outcome === 'ok') &&
			log.some((l) => l.outcome === 'refused'),
		log.slice(0, 3)
	);
	check(
		'Protokoll: abgelehnter Aufruf zu fremdem Jahrgang steht nicht drin',
		!log.some((l) => l.arguments.query === '{ events { id } }' && l.outcome === 'refused')
	);
	const munbwLog = await gql(admin, `query($e: Int!) { aiCalls(eventId: $e, all: true) }`, {
		e: munbw.id
	});
	check(
		'Protokoll: im fremden Jahrgang nichts',
		(munbwLog.data?.aiCalls ?? []).length === 0,
		munbwLog
	);
}

// ---- KI-Zugang: Verbindungen, Trennen, Protokoll-Rechte ----
async function connectionChecks({ ai, dmun, munbw }: Ctx) {
	const extra = await connect(ai);
	const list = (await gql(ai, `{ aiConnections }`)).data?.aiConnections ?? [];
	check(
		'Verbindungen: eigene stehen in der Liste',
		list.length >= 2 && list.every((x: { client: string }) => x.client === 'Check-Assistent'),
		list
	);
	const other = await login('check.noai@example.invalid');
	check(
		'Verbindungen: fremde sieht man nicht',
		((await gql(other, `{ aiConnections }`)).data?.aiConnections ?? []).length === 0
	);
	const id = list.find((x: { id: number }) => x.id)?.id;
	check(
		'Trennen: fremde Verbindung geht nicht',
		!!(await gql(other, `mutation($id: Int!) { revokeAiConnection(id: $id) }`, { id })).errors
	);
	// Die neueste Verbindung ist `extra`; die erste aus check-mcp bleibt für die weiteren Prüfungen.
	const newest = Math.max(...list.map((x: { id: number }) => x.id));
	await gql(ai, `mutation($id: Int!) { revokeAiConnection(id: $id) }`, { id: newest });
	const [first, second] = await Promise.all([
		mcp(extra.access_token, 'tools/list'),
		token({
			grant_type: 'refresh_token',
			refresh_token: extra.refresh_token,
			client_id: extra.clientId
		})
	]);
	check('Trennen: Access-Token wirkt sofort nicht mehr', first.status === 401, first.status);
	check('Trennen: Refresh-Token auch nicht', second.status === 400, second.body);

	check(
		'Protokoll: eigenes mit ai.use',
		!(await gql(ai, `query($e: Int!) { aiCalls(eventId: $e) }`, { e: dmun.id })).errors
	);
	check(
		'Protokoll: alle nur mit ai.log',
		!!(await gql(ai, `query($e: Int!) { aiCalls(eventId: $e, all: true) }`, { e: dmun.id })).errors
	);
	check(
		'Protokoll: ohne ai.use/ai.log im Jahrgang verweigert',
		!!(await gql(ai, `query($e: Int!) { aiCalls(eventId: $e) }`, { e: munbw.id })).errors
	);
	check(
		'Protokoll: Admin sieht alle',
		!(await gql(admin, `query($e: Int!) { aiCalls(eventId: $e, all: true) }`, { e: dmun.id }))
			.errors
	);
}

console.log(failed() ? `\n${failed()} Prüfung(en) fehlgeschlagen` : '\nalle Prüfungen ok');
process.exit(failed() ? 1 : 0);
