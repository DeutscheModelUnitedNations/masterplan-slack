// Prüft den MCP-Server (/mcp) und seine Anmeldung gegen den laufenden Dev-Server (bun run dev:oidc):
//   bun --env-file=.env.oidc scripts/check-mcp.ts [http://localhost:8888]
// Legt eigene Testdaten im Jahrgang 2092 an und räumt danach auf. Braucht MCP_RESOURCE (.env.oidc).
import {
	ADMIN,
	assistantToken,
	BASE,
	check,
	failed,
	gql,
	login,
	must,
	request,
	type Session
} from './devSession.ts';

const AI = 'check.ai@example.invalid';
const admin = await login(ADMIN);
const created = { events: [] as number[], roles: [] as number[] };

async function json(res: Response) {
	return res.json().catch(() => null);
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
		prm?.resource === `${BASE}/mcp` && /^http.*\/oidc$/.test(prm?.authorization_servers?.[0]),
		prm
	);
	check(
		'Metadaten: nur Scopes, die GUARD Assistenten erlaubt',
		prm?.scopes_supported?.join(' ') === 'openid offline_access',
		prm
	);
	const anon = await mcp(null, 'tools/list');
	check(
		'ohne Token: 401 mit resource_metadata',
		anon.status === 401 &&
			(anon.headers.get('www-authenticate') ?? '').includes('oauth-protected-resource/mcp'),
		anon.status
	);
	check('falsches Token: 401', (await mcp('abc.def.ghi', 'tools/list')).status === 401);

	// ---- Tokens von GUARD ----
	const early = await mcp(await assistantToken(AI), 'tools/list');
	check(
		'Token: Konto ohne Login in TMK-Bot wird mit Hinweis abgewiesen',
		early.status === 403 && early.body?.error_description?.includes('Sign in to TMK-Bot'),
		early.body
	);
	const ai = await login(AI);
	const access = await assistantToken(AI);
	const hello = await mcp(access, 'initialize', {
		protocolVersion: '2025-06-18',
		capabilities: {},
		clientInfo: { name: 'Check-Assistent', version: '1' }
	});
	check('Token: Verbinden geht', hello.status === 200 && !!hello.body?.result, hello.body);
	const forOther = await assistantToken(AI, { resource: 'https://andere.example/api' });
	check(
		'Token: für eine andere Resource wird abgewiesen',
		(await mcp(forOther, 'tools/list')).status === 401
	);
	check(
		'Token: verändert wird abgewiesen',
		(await mcp(`${access.slice(0, -6)}AAAAAA`, 'tools/list')).status === 401
	);
	const cookieToken = [...ai.cookies].find(([n]) => /access/i.test(n))![1];
	check(
		'Token: das der Browser-Sitzung gilt hier nicht',
		(await mcp(cookieToken, 'tools/list')).status === 401
	);
	check(
		'Token: wer als andere Person handelt, kommt nicht hinein',
		(await mcp(await assistantToken(AI, { actor: 'jemand' }), 'tools/list')).status === 403
	);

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
		aiPlanner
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
	aiPlanner: number;
};

async function mcpChecks(c: Ctx) {
	await connectionChecks(c);
	await readChecks(c);
	await changeChecks(c);
}

// ---- Ändern: nur freigegebene Mutationen, im Jahrgang, mit Vorschau wo nötig ----
async function changeChecks({ access, ai, dmun, dmunVbt, munbw, aiPlanner }: Ctx) {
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
		'setAiConnectionBlocked',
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
	check(
		'Ändern: neuer Tag startet im Planungsmodus, sichtbar nur mit Freigabe',
		(
			await must(admin, `query($e: Int!) { days(eventId: $e) { id planning } }`, { e: dmun.id })
		).days.find((d: { id: number }) => d.id === dayId)?.planning === true &&
			(await tool(access, 'createDay', { eventId: dmun.id, label: 'Sichtbar', planning: false }))
				.value?.pending === true
	);
	const { createDay: foreignDay } = await must(
		admin,
		`mutation($e: Int!) { createDay(eventId: $e, label: "Check fremder Tag", planning: false) { id } }`,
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
	// ---- Freigabe: was Teammitglieder erreicht, passiert erst nach dem Klick in TMK-Bot ----
	const makeVisible = () =>
		tool(access, 'setDayPlanning', { eventId: dmun.id, id: dayId, planning: false });
	const asked = await makeVisible();
	const approvalId: string = asked.value?.approvalId;
	check(
		'Freigabe: ausschalten erreicht Teammitglieder, nur Link, nichts geändert',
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
		shown.status === 200 && (await shown.text()).includes('für alle Eingeteilten sichtbar machen')
	);
	check(
		'Freigabe: nicht in fremde Rahmen einbettbar',
		shown.headers.get('x-frame-options') === 'DENY' &&
			!!shown.headers.get('content-security-policy')?.includes("frame-ancestors 'none'")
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
		`mutation($e: Int!) { createDay(eventId: $e, label: "Check Shuttle-Tag", planning: false) { id } }`,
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

	// ---- Nachrichten zu Fahrten auf „live“: jede Änderung an einer Fahrt schreibt Leute an ----
	const place = async (name: string) =>
		(
			await must(
				admin,
				`mutation($e: Int!, $n: String!) { createLocation(eventId: $e, name: $n, lat: 53.5, lng: 10.1, address: "Weg 1") { id } }`,
				{ e: dmun.id, n: name }
			)
		).createLocation.id as number;
	const [from, to] = [await place('Check Live-Start'), await place('Check Live-Ziel')];
	const { createPerson: liveRider } = await must(
		admin,
		`mutation($e: Int!) { createPerson(eventId: $e, name: "Check Zora Zylinder", email: "check.ai@example.invalid") { id alias } }`,
		{ e: dmun.id }
	);
	const { createVehicle: car } = await must(
		admin,
		`mutation($e: Int!) { createVehicle(eventId: $e, name: "Check Bus", seats: 8, plate: "HH-X 1") }`,
		{ e: dmun.id }
	);
	const make = async (title: string, shuttle: boolean) =>
		(
			await must(
				admin,
				`mutation($d: [Int!]!, $p: [ItemPerson!], $f: Int, $t: Int, $v: Int, $n: String!) { createItem(dayIds: $d, people: $p, title: $n, time: "08:00", fromLocationId: $f, locationId: $t, vehicleId: $v) }`,
				{
					d: [dayId],
					p: [{ id: liveRider.id }],
					n: title,
					f: shuttle ? from : null,
					t: to,
					v: shuttle ? car : null
				}
			)
		).createItem[0] as number;
	const trip = await make('Abholung Check Zora Zylinder', true);
	const talk = await make('Zora und [Name] reden', false);
	const row = async (id: number) =>
		(
			await must(admin, `query($d: Int!) { items(dayId: $d) { id title time delayMinutes } }`, {
				d: dayId
			})
		).items.find((i: { id: number }) => i.id === id);
	await must(
		admin,
		`mutation($r: Int!, $p: [String!]!, $n: String!) { updateRole(id: $r, name: $n, permissions: $p) }`,
		{
			r: aiPlanner,
			n: 'Check KI Planung',
			p: ['ai.use', 'schedule.edit', 'people.read', 'shuttles.edit', 'locations.edit']
		}
	);
	const late = (minutes: number) =>
		tool(access, 'setShuttleDelay', { eventId: dmun.id, itemId: trip, minutes });
	check(
		'Fahrt: ohne „live“ geht die Verspätung direkt',
		(await late(5)).value === true && (await row(trip)).delayMinutes === 5
	);
	await must(
		admin,
		`mutation($e: Int!) { setShuttleSlack(eventId: $e, mode: "live", leadMinutes: 10) }`,
		{ e: dmun.id }
	);
	const askedLate = await late(15);
	check(
		'Fahrt: mit „live“ nur nach Freigabe, Zusammenfassung ohne echten Namen',
		askedLate.value?.pending === true &&
			(await row(trip)).delayMinutes === 5 &&
			String(askedLate.value.summary).includes('Minuten: 15') &&
			!askedLate.text.includes('Zylinder'),
		askedLate.text
	);
	const latePage = await (await request(ai, approvalPage(askedLate.value?.approvalId))).text();
	check('Fahrt: die Freigabe-Seite nennt den echten Titel', latePage.includes('Zora Zylinder'));
	await press(ai, askedLate.value?.approvalId, 'approve');
	check('Fahrt: nach der Freigabe geändert', (await row(trip)).delayMinutes === 15);
	const others: [string, Record<string, unknown>][] = [
		['deleteItem', { id: trip }],
		['setAssignment', { itemId: trip, personId: liveRider.id, assigned: false }],
		['setShuttleMissed', { itemId: trip, personId: liveRider.id, missed: true }],
		['updateItem', { id: trip, dayId, title: 'x', fromLocationId: from, locationId: to }],
		['updateItem', { id: talk, dayId, title: 'x', fromLocationId: from, locationId: to }],
		[
			'createItem',
			{
				dayIds: [dayId],
				title: 'x',
				fromLocationId: from,
				locationId: to,
				people: [{ id: liveRider.id }]
			}
		],
		['updateDay', { id: dayId, label: 'KI-Testtag' }],
		['deleteDay', { id: dayId }]
	];
	for (const [name, args] of others) {
		const r = await tool(access, name, { eventId: dmun.id, ...args });
		check(
			`Fahrt: ${name} mit „live“ nur nach Freigabe`,
			r.value?.pending === true && !!(await row(trip)) && !r.text.includes('Zylinder'),
			r.text
		);
	}

	// ---- Zurückschreiben: was der Assistent liest, darf den echten Text nicht ersetzen ----
	const read = await tool(access, 'graphql_query', {
		eventId: dmun.id,
		query: `query($d: Int!) { items(dayId: $d) { id title } }`,
		variables: { d: dayId }
	});
	const seen = (read.value?.items ?? []).find((i: { id: number }) => i.id === talk)?.title;
	const retitle = (title: string) =>
		tool(access, 'updateItem', { eventId: dmun.id, id: talk, dayId, title, time: '10:00' });
	const same = await retitle(seen);
	check(
		'Text: unverändert zurückgeschickt bleibt wörtlich, die Uhrzeit ändert sich',
		seen.includes(liveRider.alias) &&
			!same.isError &&
			(await row(talk)).title === 'Zora und [Name] reden' &&
			String((await row(talk)).time).startsWith('10:00'),
		{ seen, same: same.text }
	);
	check('Text: [Name] in neuem Text wird abgelehnt', (await retitle(`Neu: ${seen}`)).isError);
	await retitle(`Treffen mit ${liveRider.alias}`);
	check(
		'Text: Pseudonym wird zum echten Namen',
		(await row(talk)).title === 'Treffen mit Check Zora Zylinder',
		await row(talk)
	);

	// Eben verschickte Nachrichten folgen der Fahrt auch nach dem Ausschalten noch einen Tag (shuttleBot.ts).
	// Nur mit dem Fake-Slack: hier geht eine echte Nachricht raus.
	const { slackStatus } = await must(admin, `{ slackStatus(workspace: "DMUN") { team } }`);
	const announced = slackStatus.team === 'Fake-Slack' ? await announcedTrip() : null;
	async function announcedTrip() {
		// In fünf Minuten, also fällig; kurz vor Mitternacht ist das schon der nächste Tag
		const [date, time] = new Date(Date.now() + 5 * 60_000)
			.toLocaleString('sv-SE', { timeZone: 'Europe/Berlin' })
			.split(' ');
		const { createPerson: ole } = await must(
			admin,
			`mutation($e: Int!) { createPerson(eventId: $e, name: "Ole Olive", email: "ole@example.invalid") { id } }`,
			{ e: dmun.id }
		);
		// Eigene Orte: die andere Fahrt soll danach nicht mehr als angekündigt gelten
		const [hier, dort] = [await place('Check Hier'), await place('Check Dort')];
		const { createDay: soon } = await must(
			admin,
			`mutation($e: Int!, $d: String!) { createDay(eventId: $e, label: "Gleich", date: $d, planning: false) { id } }`,
			{ e: dmun.id, d: date }
		);
		const { createItem } = await must(
			admin,
			`mutation($d: [Int!]!, $p: [ItemPerson!], $f: Int, $t: Int, $h: String) { createItem(dayIds: $d, people: $p, title: "Check angekündigt", time: $h, fromLocationId: $f, locationId: $t) }`,
			{ d: [soon.id], p: [{ id: ole.id }], f: hier, t: dort, h: time.slice(0, 5) }
		);
		// Jede Änderung am Status gleicht die Nachrichten sofort ab
		await must(admin, `mutation($i: Int!) { setShuttleDelay(itemId: $i, minutes: 1) }`, {
			i: createItem[0]
		});
		const sent = async () =>
			(
				(await (await fetch(`${process.env.SLACK_FAKE_URL}/_sent`)).json()) as { channel: string }[]
			).some((m) => m.channel === 'UNEW003');
		for (let i = 0; i < 50 && !(await sent()); i++) await new Promise((r) => setTimeout(r, 200));
		check('Fahrt: „live“ schreibt die Mitfahrenden an', await sent());
		return createItem[0] as number;
	}

	// Weggelassen heißt unverändert (das Kennzeichen sieht der Assistent nicht einmal)
	await must(
		admin,
		`mutation($e: Int!) { setShuttleSlack(eventId: $e, mode: "off", leadMinutes: 10) }`,
		{ e: dmun.id }
	);
	const after = (id: number) =>
		tool(access, 'setShuttleDelay', { eventId: dmun.id, itemId: id, minutes: 20 });
	if (announced)
		check(
			'Fahrt: schon angekündigt, auch nach dem Ausschalten nur mit Freigabe',
			(await after(announced)).value?.pending === true
		);
	check(
		'Fahrt: nie angekündigt, nach dem Ausschalten wieder direkt',
		(await after(trip)).value === true
	);
	await tool(access, 'updateVehicle', { eventId: dmun.id, id: car, name: 'Check Bus 2', seats: 9 });
	await tool(access, 'updateLocation', { eventId: dmun.id, id: to, name: 'Check Ziel 2' });
	await tool(access, 'updateDay', { eventId: dmun.id, id: dayId, label: 'KI-Testtag 2' });
	const kept = await must(
		admin,
		`query($e: Int!) { vehicles(eventId: $e) { id name plate } locations(eventId: $e) { id name lat lng address } days(eventId: $e) { id label date } }`,
		{ e: dmun.id }
	);
	const of = (list: { id: number }[], id: number) => JSON.stringify(list.find((x) => x.id === id));
	check(
		'Weggelassen: Kennzeichen, Koordinaten und Datum bleiben',
		/Check Bus 2.*HH-X 1/.test(of(kept.vehicles, car)) &&
			/Check Ziel 2.*53\.5.*10\.1.*Weg 1/.test(of(kept.locations, to)) &&
			/KI-Testtag 2.*2092-03-10/.test(of(kept.days, dayId)),
		kept
	);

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
		/^C\S+ M\S+$/.test(anna?.name) && anna?.name === annaRow.alias,
		people.value ?? people.text
	);
	check('Lesen: E-Mail geschwärzt', anna?.email === '[redacted]', anna);
	check(
		'Lesen: nirgends der volle Name oder die E-Mail',
		!people.text.includes('Müller') && !people.text.includes('@example')
	);
	const { createDay: nameDay } = await must(
		admin,
		`mutation($e: Int!) { createDay(eventId: $e, label: "Check Namens-Tag", planning: false) { id } }`,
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
			await q(
				dmun.id,
				`mutation($e: Int!) { createDay(eventId: $e, label: "x", planning: false) { id } }`,
				{
					e: dmun.id
				}
			)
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
async function connectionChecks({ access, ai, dmun, munbw }: Ctx) {
	const second = { client: 'https://assistent.example/client.json' };
	await mcp(await assistantToken(AI, second), 'tools/list');
	type Row = { id: number; client: string; blocked: boolean };
	const rows = async (s: Session) =>
		((await gql(s, `{ aiConnections }`)).data?.aiConnections ?? []) as Row[];
	const list = await rows(ai);
	const extra = list.find((x) => x.client === 'assistent.example');
	check(
		'Verbindungen: eigene stehen mit Namen in der Liste',
		!!extra && list.some((x) => x.client === 'Check-Assistent'),
		list
	);
	const other = await login('check.noai@example.invalid');
	check('Verbindungen: fremde sieht man nicht', (await rows(other)).length === 0);
	const block = (s: Session, blocked: boolean) =>
		gql(s, `mutation($id: Int!, $b: Boolean!) { setAiConnectionBlocked(id: $id, blocked: $b) }`, {
			id: extra?.id,
			b: blocked
		});
	check('Trennen: fremde Verbindung geht nicht', !!(await block(other, true)).errors);
	const old = await assistantToken(AI, second);
	await block(ai, true);
	const status = async (t: string) => (await mcp(t, 'tools/list')).status;
	check('Trennen: wirkt sofort', (await status(old)) === 403);
	check(
		'Trennen: auch neue Tokens von GUARD helfen nicht',
		(await status(await assistantToken(AI, second))) === 403
	);
	check('Trennen: andere Assistenten bleiben verbunden', (await status(access)) === 200);
	await block(ai, false);
	check('Wieder zulassen: der Assistent darf wieder', (await status(old)) === 200);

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
