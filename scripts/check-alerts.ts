// Meldungen ans Orga-Team über den echten Takt des Shuttle-Bots (alle 30 s): Was der Test gezeigt hat,
// meldet „live“ noch einmal, jeweils nur einmal. Nur gegen den Fake-Slack (bun run check:all); legt
// MUNBW 2096 an und löscht es wieder. Die Channels stehen für sich (fakeSlack.ts), damit das neben
// check-flows laufen kann.
import { ALERT_CHANNEL, ALERT_TEST_CHANNEL, type SentMessage } from './fakeSlack';
import { ADMIN, check, failed, login, must } from './devSession';

const SLACK = process.env.SLACK_FAKE_URL ?? 'http://localhost:9402';
const admin = await login(ADMIN);
const { slackStatus } = await must(admin, `{ slackStatus(workspace: "MUNBW") { team } }`);
if (slackStatus.team !== 'Fake-Slack')
	throw new Error('Die App spricht nicht mit dem Fake-Slack (SLACK_API_URL) - abgebrochen.');

const { createEvent: event } = await must(
	admin,
	`mutation { createEvent(project: "munbw", year: 2096, kind: "konferenz") { id } }`
);
try {
	const e = event.id;
	const { a, b } = await must(
		admin,
		`mutation($e: Int!) { a: createLocation(eventId: $e, name: "Check-Start") { id } b: createLocation(eventId: $e, name: "Check-Ziel") { id } }`,
		{ e }
	);
	const { createPerson: person } = await must(
		admin,
		`mutation($e: Int!) { createPerson(eventId: $e, name: "Check Fehlt") { id } }`,
		{ e }
	);
	const { createDay: day } = await must(
		admin,
		`mutation($e: Int!, $d: String!) { createDay(eventId: $e, label: "Heute", date: $d) { id } }`,
		{ e, d: new Date().toLocaleDateString('sv-SE', { timeZone: 'Europe/Berlin' }) }
	);
	const { createItem: ids } = await must(
		admin,
		`mutation($d: [Int!]!, $p: [ItemPerson!], $a: Int, $b: Int) { createItem(dayIds: $d, people: $p, title: "Check-Fahrt", time: "23:50", fromLocationId: $a, locationId: $b) }`,
		{ d: [day.id], p: [{ id: person.id }], a: a.id, b: b.id }
	);
	await must(
		admin,
		`mutation($i: Int!, $p: Int!) { setShuttleMissed(itemId: $i, personId: $p, missed: true) }`,
		{ i: ids[0], p: person.id }
	);
	const mode = (m: string) =>
		must(
			admin,
			`mutation($e: Int!, $m: String!) { setShuttleSlack(eventId: $e, mode: $m, leadMinutes: 0) }`,
			{ e, m }
		);
	const missing = async (channel: string) =>
		((await (await fetch(`${SLACK}/_alerts`)).json()) as SentMessage[]).filter(
			(m) => m.channel === channel && m.text.endsWith('MUNBW 2096: 1 Meldung')
		).length;
	// Ein Takt sind 30 s
	const arrives = async (channel: string) => {
		for (let i = 0; i < 80 && !(await missing(channel)); i++) await Bun.sleep(500);
		return missing(channel);
	};
	await must(
		admin,
		`mutation($e: Int!, $c: String!) { setShuttleAlertChannel(eventId: $e, channel: $c) }`,
		{ e, c: ALERT_CHANNEL }
	);
	await mode('test');
	check('Meldung im Test: nur im Test-Channel', (await arrives(ALERT_TEST_CHANNEL)) === 1);
	check('Meldung im Test: nicht im Orga-Channel', (await missing(ALERT_CHANNEL)) === 0);
	await mode('live');
	check('Nach dem Umschalten: auch im Orga-Channel', (await arrives(ALERT_CHANNEL)) === 1);
	check(
		'Der Test-Channel bekommt sie nicht noch einmal',
		(await missing(ALERT_TEST_CHANNEL)) === 1
	);
} finally {
	await must(admin, `mutation($id: Int!) { deleteEvent(id: $id) }`, { id: event.id });
}
console.log(failed() ? `\n${failed()} Prüfung(en) fehlgeschlagen` : '\nalle Prüfungen ok');
process.exit(failed() ? 1 : 0);
