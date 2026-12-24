// Meldungen ans Orga-Team über den echten Takt des Shuttle-Bots (alle 30 s): Was der Test gezeigt hat,
// meldet „live“ noch einmal, jeweils nur einmal. Nur gegen den Fake-Slack (bun run check:all); legt
// MUNBW 2096 an und löscht es wieder. Die Channels stehen für sich (fakeSlack.ts), damit das neben
// check-flows laufen kann.
import { createHmac } from 'node:crypto';
import { ALERT_CHANNEL, ALERT_TEST_CHANNEL, ALERT_USER, type SentMessage } from './fakeSlack';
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
		`mutation($e: Int!, $d: String!) { createDay(eventId: $e, label: "Heute", date: $d, planning: false) { id } }`,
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

	// ---- Gespeichertes Slack-Konto ohne E-Mail: bekommt die Nachricht und darf seine Fahrt abhaken ----
	const { createPerson: rider } = await must(
		admin,
		`mutation($e: Int!) { createPerson(eventId: $e, name: "Check Konto") { id } }`,
		{ e }
	);
	await must(
		admin,
		`mutation($e: Int!, $p: Int!, $s: String!) { setPersonSlack(eventId: $e, personId: $p, workspace: "MUNBW", slackId: $s) }`,
		{ e, p: rider.id, s: ALERT_USER.id }
	);
	const add = async (p: number) =>
		(
			await must(
				admin,
				`mutation($d: [Int!]!, $p: [ItemPerson!], $t: String!, $a: Int, $b: Int) { createItem(dayIds: $d, people: $p, title: "Check-Konto", time: $t, fromLocationId: $a, locationId: $b) }`,
				{
					d: [day.id],
					p: [{ id: p }],
					t: new Date().toLocaleTimeString('de-DE', {
						timeZone: 'Europe/Berlin',
						hour: '2-digit',
						minute: '2-digit'
					}),
					a: a.id,
					b: b.id
				}
			)
		).createItem[0] as number;
	const own = await add(rider.id);
	const foreign = await add(person.id);
	const dms = async () =>
		((await (await fetch(`${SLACK}/_alerts`)).json()) as SentMessage[]).filter(
			(m) => m.channel === ALERT_USER.id && m.method === 'chat.postMessage'
		).length;
	for (let i = 0; i < 80 && !(await dms()); i++) await Bun.sleep(500);
	check('Gespeichertes Konto ohne E-Mail: eine Nachricht zur eigenen Fahrt', (await dms()) === 1);
	const click = async (item: number) => {
		const body = new URLSearchParams({
			payload: JSON.stringify({
				type: 'block_actions',
				user: { id: ALERT_USER.id },
				actions: [{ action_id: 'shuttle_departed', value: String(item) }]
			})
		}).toString();
		const ts = String(Math.floor(Date.now() / 1000));
		await fetch(`${process.env.BASE_URL}/api/slack/munbw`, {
			method: 'POST',
			headers: {
				'content-type': 'application/x-www-form-urlencoded',
				'x-slack-request-timestamp': ts,
				'x-slack-signature': `v0=${createHmac('sha256', 'fake').update(`v0:${ts}:${body}`).digest('hex')}`
			},
			body
		});
		await Bun.sleep(1500);
		const { items } = await must(admin, `query($d: Int!) { items(dayId: $d) { id departedAt } }`, {
			d: day.id
		});
		return !!items.find((i: { id: number }) => i.id === item).departedAt;
	};
	check('Gespeichertes Konto: hakt die eigene Fahrt ab', await click(own));
	check('Gespeichertes Konto: eine fremde Fahrt nicht', !(await click(foreign)));
} finally {
	await must(admin, `mutation($id: Int!) { deleteEvent(id: $id) }`, { id: event.id });
}
console.log(failed() ? `\n${failed()} Prüfung(en) fehlgeschlagen` : '\nalle Prüfungen ok');
process.exit(failed() ? 1 : 0);
