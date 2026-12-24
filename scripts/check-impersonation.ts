// Prüft „Als diese Person anmelden“ gegen die laufende App und den Mock-Login:
//   bun --env-file=.env.oidc scripts/check-impersonation.ts
// Legt eigene Testdaten im Jahrgang 2093 an und räumt danach auf.
import { ADMIN, BASE, check, failed, gql, login, must, request, type Session } from './devSession';

const TARGET = 'check.ziel@example.invalid';
const admin = await login(ADMIN);
const start = (s: Session, personId: number) =>
	request(s, `${BASE}/api/impersonation`, {
		method: 'POST',
		headers: { 'content-type': 'application/json' },
		body: JSON.stringify({ personId })
	});
const stop = (s: Session) => request(s, `${BASE}/api/impersonation`, { method: 'DELETE' });
const refused = async (s: Session, query: string, variables = {}) =>
	!!(await gql(s, query, variables)).errors;

let eventId = 0;
let roleId = 0;
try {
	const { createEvent } = await must(
		admin,
		`mutation { createEvent(project: "dmun", year: 2093, kind: "konferenz") { id editionId } }`
	);
	eventId = createEvent.id;
	const person = async (name: string, email: string | null) =>
		(
			await must(
				admin,
				`mutation($e: Int!, $n: String!, $m: String) { createPerson(eventId: $e, name: $n, email: $m) { id } }`,
				{ e: eventId, n: name, m: email }
			)
		).createPerson.id as number;
	const target = await person('Check Ziel', TARGET);
	const boss = await person('Check Admin', ADMIN);
	const noMail = await person('Check Ohne Adresse', null);
	roleId = (
		await must(
			admin,
			`mutation { createRole(name: "Check Impersonation", permissions: ["schedule.edit", "people.edit", "shuttles.edit", "slack.send_live", "roles.manage", "ai.use", "ai.log"]) { id } }`
		)
	).createRole.id;
	await must(
		admin,
		`mutation($e: String!, $r: Int!, $ed: Int) { createRoleAssignment(email: $e, roleId: $r, editionId: $ed) { id } }`,
		{ e: TARGET, r: roleId, ed: createEvent.editionId }
	);
	const { createDay: day } = await must(
		admin,
		`mutation($e: Int!) { createDay(eventId: $e, label: "Check-Tag", date: "2093-03-10", planning: false) { id } }`,
		{ e: eventId }
	);

	// ---- Wer darf, und als wen ----
	check('Ohne früheren Login der Person: abgewiesen', (await start(admin, target)).status === 409);
	const self = await login(TARGET);
	check('Nur Global Admins', (await start(self, boss)).status === 403);
	check('Nicht als andere Global Admins', (await start(admin, boss)).status === 403);
	check('Nicht ohne E-Mail', (await start(admin, noMail)).status === 400);
	const res = await start(admin, target);
	check('Beginnt', res.status === 204, res.status === 204 ? '' : await res.text());
	check('Keine zweite gleichzeitig', (await start(admin, target)).status === 409);

	// ---- Es gelten nur die Rechte der Person ----
	const page = await (await request(admin, `${BASE}/plan`)).text();
	check(
		'Seite nennt die andere Person und „Beenden“',
		page.includes(TARGET) && page.includes('Beenden')
	);
	const { mySchedule } = await must(admin, `{ mySchedule }`);
	check(
		'„Mein Plan“ ist der der Person',
		mySchedule.match?.name === 'Check Ziel',
		mySchedule.match
	);
	const { events } = await must(admin, `{ events { id } }`);
	check('Sieht nur ihre Veranstaltungen', events.length === 1 && events[0].id === eventId, events);
	check(
		'Veranstaltung anlegen gesperrt',
		await refused(
			admin,
			`mutation { createEvent(project: "dmun", year: 2094, kind: "vbt") { id } }`
		)
	);
	check(
		'Rollen zuweisen gesperrt, obwohl die Person es darf',
		await refused(
			admin,
			`mutation($r: Int!, $ed: Int) { createRoleAssignment(email: "x@example.invalid", roleId: $r, editionId: $ed) { id } }`,
			{ r: roleId, ed: createEvent.editionId }
		)
	);
	check(
		'KI-Protokoll gesperrt',
		await refused(admin, `query($e: Int!) { aiCalls(eventId: $e) }`, { e: eventId })
	);
	check(
		'KI-Verbindungen gesperrt',
		await refused(admin, `mutation { setAiConnectionBlocked(id: 1, blocked: true) }`)
	);
	const send = (test: boolean) =>
		gql(
			admin,
			`mutation($e: Int!, $d: Int!, $t: Boolean) { sendMessages(eventId: $e, dayId: $d, entries: [], test: $t) }`,
			{ e: eventId, d: day.id, t: test }
		);
	check('Echter Slack-Versand gesperrt', !!(await send(false)).errors);
	check('Test-Channel bleibt erlaubt', !(await send(true)).errors);
	check(
		'Kalender-Abo der Person gesperrt',
		await refused(admin, `mutation($e: Int!) { createCalendarLink(eventId: $e) }`, { e: eventId })
	);
	check(
		'Freigaben gesperrt',
		(await request(admin, `${BASE}/freigabe/00000000-0000-4000-8000-000000000000`)).status === 403
	);

	// ---- Fahrten: abhaken nur, solange das niemanden echt anschreibt ----
	const place = async (name: string) =>
		(
			await must(
				await login(ADMIN),
				`mutation($e: Int!, $n: String!) { createLocation(eventId: $e, name: $n) { id } }`,
				{ e: eventId, n: name }
			)
		).createLocation.id as number;
	const [from, to] = [await place('Check A'), await place('Check B')];
	const { createItem } = await must(
		admin,
		`mutation($d: Int!, $f: Int!, $t: Int!) { createItem(dayIds: [$d], title: "Check-Fahrt", time: "10:00", fromLocationId: $f, locationId: $t, people: [{ id: ${target}, driver: true }]) }`,
		{ d: day.id, f: from, t: to }
	);
	const trip = createItem[0] as number;
	const depart = () =>
		refused(admin, `mutation($i: Int!) { setShuttleDeparted(itemId: $i, departed: true) }`, {
			i: trip
		});
	const plain = await login(ADMIN);
	const mode = (m: string) =>
		must(
			plain,
			`mutation($e: Int!, $m: String!) { setShuttleSlack(eventId: $e, mode: $m, leadMinutes: 15) }`,
			{ e: eventId, m }
		);
	await mode('live');
	check('Fahrt abhaken gesperrt bei echten Slack-Nachrichten', await depart());
	await mode('off');
	check('Fahrt abhaken sonst erlaubt', !(await depart()));

	// ---- Verlauf nennt beide ----
	const { history } = await must(plain, `query($i: Int!) { history(kind: "item", id: $i) }`, {
		i: trip
	});
	check(
		'Verlauf nennt auch die echte Person',
		history.every((h: { by: string }) => h.by === 'Check Admin als Check Ziel') &&
			history.length > 0,
		history
	);

	// ---- Hängt an der eigenen Sitzung ----
	const thief: Session = { cookies: new Map((await login('check.dieb@example.invalid')).cookies) };
	for (const [name, value] of admin.cookies)
		if (/impersonat/i.test(name)) thief.cookies.set(name, value);
	const { mySchedule: stolen } = await must(thief, `{ mySchedule }`);
	check('Die Tokens nützen in einer fremden Sitzung nichts', stolen.match === null, stolen);

	// ---- Abgelaufen: eine Seite, die noch „angemeldet als“ zeigt, ändert nichts mit den eigenen Rechten ----
	const expired: Session = {
		cookies: new Map([...admin.cookies].filter(([name]) => !/impersonat/i.test(name)))
	};
	const rename = await request(expired, `${BASE}/api/graphql`, {
		method: 'POST',
		headers: { 'content-type': 'application/json', 'x-impersonating': '1' },
		body: JSON.stringify({ query: `mutation { updatePerson(id: ${target}, name: "Falsch") }` })
	});
	check(
		'Abgelaufen: die offene Seite wird abgewiesen',
		rename.status === 409 && (await rename.text()).includes('neu laden')
	);

	// ---- Beenden ----
	check('Beendet', (await stop(admin)).status === 204);
	check(
		'Danach wieder mit den eigenen Rechten',
		!(await refused(admin, `query($e: Int!) { aiCalls(eventId: $e, all: true) }`, {
			e: eventId
		})) && !(await (await request(admin, `${BASE}/plan`)).text()).includes('Beenden')
	);
} finally {
	const clean = await login(ADMIN);
	if (eventId) await gql(clean, `mutation($id: Int!) { deleteEvent(id: $id) }`, { id: eventId });
	if (roleId) await gql(clean, `mutation($id: Int!) { deleteRole(id: $id) }`, { id: roleId });
}
console.log(failed() ? `\n${failed()} Prüfung(en) fehlgeschlagen` : '\nalle Prüfungen ok');
process.exit(failed() ? 1 : 0);
