// Browser-Tests der Hauptabläufe mit den Demo-Daten (bun run db:seed:demo) und dem Fake-Slack:
// „Mein Plan“ als Teammitglied, Slack-Versand (Test und echt), Import einer exportierten Datei,
// KI-Zugang verbinden und trennen. Läuft in bun run check:all; allein braucht es eine App mit
// SLACK_API_URL auf einen Fake-Slack (SLACK_FAKE_URL) und MCP_RESOURCE.
import { tmpdir } from 'node:os';
import ExcelJS from 'exceljs';
import { chromium, type Browser, type Page } from 'playwright-core';
import { PLANNING_KINDS, type WarningKind } from '../src/lib/positions';
import { DEMO_PEOPLE, DEMO_YEAR, FAKE_SLACK_USERS } from './demoData';
import { IMPORT_CHANNEL, TEST_CHANNEL, type SentMessage } from './fakeSlack';
import {
	ADMIN,
	assistantToken,
	BASE,
	signInOn,
	check,
	failed,
	gql,
	login,
	must,
	request
} from './devSession';

const SLACK = process.env.SLACK_FAKE_URL ?? 'http://localhost:9402';
const browser: Browser = await chromium.launch({ executablePath: process.env.CHROMIUM_PATH });
const admin = await login(ADMIN);
const { events } = await must(admin, `{ events { id project year } }`);
const demo = events.find(
	(e: { project: string; year: number }) => e.project === 'dmun' && e.year === DEMO_YEAR
)?.id as number | undefined;
if (!demo) throw new Error(`Keine Demo-Veranstaltung DMUN ${DEMO_YEAR}: erst bun run db:seed:demo`);
// Sicherung: Hier wird echt versendet. Nur gegen eine App, die mit dem Fake-Slack spricht.
const { slackStatus } = await must(admin, `{ slackStatus(workspace: "DMUN") { team } }`);
if (slackStatus.team !== 'Fake-Slack')
	throw new Error('Die App spricht nicht mit dem Fake-Slack (SLACK_API_URL) - abgebrochen.');

const pageErrors: string[] = [];
// Anmelden wie ein Mensch, über die Login-Seite des Mock-OIDC.
async function signIn(email: string): Promise<Page> {
	const page = await (await browser.newContext({ locale: 'de-DE' })).newPage();
	page.setDefaultTimeout(15_000);
	page.on('pageerror', (e) => pageErrors.push(e.message.split('\n')[0]));
	await signInOn(page, email);
	return page;
}
const sent = async (): Promise<SentMessage[]> => (await fetch(`${SLACK}/_sent`)).json();
await fetch(`${SLACK}/_reset`);

try {
	// ---- Mein Plan: nur der eigene Zeitplan, ohne Rolle ----
	const alma = DEMO_PEOPLE[0];
	const me = await signIn(alma.email);
	await me.goto(`${BASE}/plan`);
	await me.getByText(`Für ${alma.name}`).waitFor();
	const plan = await me.locator('main').innerText();
	check(
		'Mein Plan: eigener Name und Programm',
		plan.includes('Frühstück') && plan.includes('Plenum')
	);
	check(
		'Mein Plan: Verantwortliche stehen am Termin',
		plan.includes(`Verantwortlich: ${alma.name}, ${DEMO_PEOPLE[1].name}`),
		plan.slice(0, 800)
	);
	check('Mein Plan: keine Verwaltung ohne Rolle', !(await me.getByText('Ablaufplan').count()));
	await me.getByRole('button', { name: 'Kalender', exact: true }).click();
	await me.waitForURL(/ansicht=kalender/);
	check('Mein Plan: Kalenderansicht', true);
	await me.context().close();

	// ---- Ablaufplan: Verantwortliche im Programmpunkt ----
	const page = await signIn(ADMIN);
	await page.goto(`${BASE}/ablauf?event=${demo}`);
	await page.locator('main').getByText('Plenum', { exact: true }).first().click();
	const crown = page.getByRole('button', { name: `${alma.name} ist verantwortlich` });
	await crown.waitFor();
	check(
		'Ablaufplan: Krone gedrückt, Zahl in der Übersicht',
		(await crown.getAttribute('aria-pressed')) === 'true' &&
			(await page.locator('.side-panel').innerText()).includes('2 verantwortlich'),
		await crown.getAttribute('aria-pressed')
	);
	await crown.click();
	check(
		'Ablaufplan: Krone schaltet um',
		(await page.locator('.side-panel').innerText()).includes('1 verantwortlich')
	);
	await crown.click();
	await page.keyboard.press('Escape');

	// ---- „Mein Plan“ einer anderen Person: aus dem Personen-Panel, nur lesen ----
	{
		await page.goto(`${BASE}/personen?event=${demo}`);
		await page.locator('main tbody tr', { hasText: 'Alma Ahorn' }).click();
		await page.getByRole('link', { name: '„Mein Plan“ ansehen' }).click();
		await page.getByRole('heading', { name: 'Plan von Alma Ahorn' }).waitFor();
		await page.getByRole('button', { name: 'Anreise' }).click();
		await page.locator('main').getByText('Bus 1 (').first().waitFor();
		check(
			'Fremder Plan: ohne Abhaken, Anwesenheit und Kalender-Abo',
			(await page.getByRole('button', { name: 'Losgefahren' }).count()) === 0 &&
				(await page.locator('main button', { hasText: 'Kalender-Abo' }).count()) === 0
		);
		await page.getByRole('link', { name: 'Mein Plan', exact: true }).click();
		await page.getByRole('heading', { name: 'Mein Plan' }).waitFor();

		// Ohne das Recht: Agenda und Ping sagen, was fehlt, und antworten aufs Anklopfen
		const { people } = await must(admin, `query($e: Int!) { people(eventId: $e) { id name } }`, {
			e: demo
		});
		const alma = people.find((p: { name: string }) => p.name === 'Alma Ahorn').id;
		const guest = await signIn(DEMO_PEOPLE[1].email);
		await guest.goto(`${BASE}/plan?event=${demo}&person=${alma}`);
		await guest.getByText('Dir fehlt die Berechtigung').waitFor();
		const said = async () => (await guest.locator('blockquote').allInnerTexts()).join();
		const first = await said();
		await guest.getByRole('button', { name: 'Anklopfen' }).click();
		check('Gesperrter Plan: Anklopfen bringt eine neue Antwort', (await said()) !== first);
		await guest.getByRole('link', { name: 'Zu „Mein Plan“' }).click();
		await guest.getByText('Für Bruno Birke').first().waitFor();
		check('Gesperrter Plan: zurück zum eigenen', true);
	}

	// ---- Aufgaben: vorschlagen, erst nach „Einteilen“ ausgewählt, Übersicht ----
	{
		const boss = await signIn(ADMIN);
		await boss.goto(`${BASE}/ablauf?event=${demo}`);
		await boss.locator('main').getByText('Spülen').first().click();
		const panel = boss.locator('.side-panel');
		const picked = () => panel.locator('li input:checked').count();
		await panel.getByLabel('Benötigte Personen').fill('4');
		await panel.getByRole('button', { name: 'Person vorschlagen' }).click();
		await panel.getByText('bisher 0× dran').waitFor();
		check('Aufgaben: Vorschlag teilt noch niemanden ein', (await picked()) === 3, await picked());
		await panel.getByRole('button', { name: 'Einteilen', exact: true }).click();
		await boss.waitForTimeout(300);
		check('Aufgaben: „Einteilen“ hakt die Person an', (await picked()) === 4, await picked());
		await panel.getByRole('button', { name: 'Speichern' }).click();
		await panel.waitFor({ state: 'detached' });
		await boss.goto(`${BASE}/personen?event=${demo}&ansicht=aufgaben`);
		await boss.locator('main tbody tr').first().waitFor();
		const counts = await boss.locator('main tbody tr td:nth-child(2)').allInnerTexts();
		check(
			'Aufgaben: Übersicht, seltenste zuerst',
			counts.map(Number).reduce((a, b) => a + b, 0) === 10 &&
				counts.every((n, i) => !i || Number(counts[i - 1]) <= Number(n)),
			counts
		);
		const column = (n: number) => boss.locator(`main tbody tr td:nth-child(${n})`).allInnerTexts();
		await boss.getByRole('button', { name: 'Anzahl' }).click();
		const most = (await column(2)).map(Number);
		check('Aufgaben: umgekehrt sortiert', most[0] === Math.max(...most) && most.at(-1) === 0, most);
		await boss.goto(`${BASE}/personen?event=${demo}`);
		await boss.locator('main tbody tr').first().waitFor();
		const names = await column(1);
		await boss.getByRole('columnheader', { name: 'Name' }).getByRole('button').click();
		check(
			'Personen: Klick auf „Name“ dreht die Liste um',
			(await column(1)).join() === names.toReversed().join(),
			names
		);
	}

	// ---- Getränkeliste: über den QR-Link hinein, Strich machen, zurücknehmen ----
	{
		const eva = await signIn(DEMO_PEOPLE[0].email);
		await eva.setViewportSize({ width: 390, height: 800 });
		await eva.goto(`${BASE}/meine-getraenke?event=${demo}`);
		const section = eva.locator('main');
		await section.locator('li', { hasText: 'Cola' }).first().waitFor();
		const row = section.locator('li', { hasText: 'Cola' }).first();
		await row.getByRole('button', { name: 'Strich machen' }).click();
		await row.getByText('3 Striche').waitFor();
		await row.getByRole('button', { name: 'zurücknehmen' }).click();
		await row.getByText('2 Striche').waitFor();
		check(
			'Getränke: Betrag stimmt, Strich von anderen genannt',
			/3,40/.test(await section.innerText()) && (await section.innerText()).includes('Bruno Birke'),
			await section.innerText()
		);
		// Strich für jemand anderen: Name getippt und angetippt
		const ownWater = await section
			.locator('[data-tour=sorten] li', { hasText: 'Wasser' })
			.innerText();
		const who = eva.getByRole('combobox', { name: 'Strich für' });
		await who.click();
		await who.fill('LARCH');
		const found = eva.getByRole('option');
		check(
			'Getränke: Name tippen findet die Person',
			(await found.allInnerTexts()).join() === 'Lena Lärche'
		);
		await found.first().click();
		check(
			'Getränke: nach der Wahl ist die Tastatur zu',
			(await who.inputValue()) === 'Lena Lärche' &&
				(await who.evaluate((e) => e !== document.activeElement))
		);
		await section.getByRole('button', { name: 'Strich machen für Lena Lärche: Wasser' }).click();
		const forLena = section.locator('li', { hasText: 'Lena Lärche' });
		await forLena.waitFor();
		await eva.waitForTimeout(200);
		check(
			'Getränke: Strich für andere ändert die eigene Liste nicht',
			(await section.locator('[data-tour=sorten] li', { hasText: 'Wasser' }).innerText()) ===
				ownWater
		);
		await forLena.getByRole('button', { name: 'Zurücknehmen' }).click();
		await forLena.waitFor({ state: 'detached' });
	}

	// ---- Getränkeliste: ein Strich von jemand anderem erscheint ohne Neuladen ----
	{
		const eva = await signIn(DEMO_PEOPLE[0].email);
		await eva.goto(`${BASE}/meine-getraenke?event=${demo}`);
		const row = eva.locator('main li', { hasText: 'Cola' }).first();
		await row.getByText('2 Striche').waitFor();
		await eva.getByTitle('Änderungen erscheinen von selbst').waitFor();
		const bruno = await login(DEMO_PEOPLE[1].email);
		const { myDrinks } = await must(bruno, `query($e: Int!) { myDrinks(eventId: $e) }`, {
			e: demo
		});
		const { addDrinkStroke: id } = await must(
			bruno,
			`mutation($d: Int!, $p: Int) { addDrinkStroke(drinkId: $d, personId: $p) }`,
			{
				d: myDrinks.drinks.find((d: { name: string }) => d.name === 'Cola').id,
				p: myDrinks.people.find((p: { name: string }) => p.name === DEMO_PEOPLE[0].name).id
			}
		);
		const seen = await row
			.getByText('3 Striche')
			.waitFor({ timeout: 6000 })
			.then(
				() => true,
				() => false
			);
		check('Getränke: Strich von anderen erscheint von selbst', seen);
		await must(bruno, `mutation($i: Int!) { removeDrinkStroke(id: $i) }`, { i: id });
		await row.getByText('2 Striche').waitFor();
	}

	// ---- Getränkeliste der Orga: Sorte, Preis, schließen, Abrechnung ----
	{
		const boss = await signIn(ADMIN);
		await boss.context().grantPermissions(['clipboard-read', 'clipboard-write']);
		await boss.goto(`${BASE}/getraenke?event=${demo}`);
		const main = boss.locator('main');
		const panel = boss.locator('.side-panel');
		const confirm = (name: string) =>
			boss.locator('dialog.modal[open]').getByRole('button', { name, exact: true }).click();
		await main.getByText('Alma Ahorn').waitFor();
		await boss.getByRole('button', { name: 'Sorte', exact: true }).click();
		await panel.getByLabel('Name').fill('Test-Limo');
		await panel.getByLabel('Preis in Euro').fill('viel');
		check(
			'Getränkeliste: unlesbarer Preis lässt sich nicht speichern',
			(await panel.getByText('Bitte einen Betrag').isVisible()) &&
				(await panel.getByRole('button', { name: 'Speichern' }).isDisabled())
		);
		await panel.getByLabel('Preis in Euro').fill('1,5');
		await panel.getByRole('button', { name: 'Speichern' }).click();
		const limo = main.locator('li', { hasText: 'Test-Limo' });
		await limo.waitFor();
		check(
			'Getränkeliste: neue Sorte mit Preis',
			/1,50/.test(await limo.innerText()),
			await limo.innerText()
		);
		await limo.getByRole('button').click();
		await panel.getByRole('button', { name: 'Löschen' }).click();
		await confirm('Löschen');
		await limo.waitFor({ state: 'detached' });
		check('Getränkeliste: Sorte ohne Striche gelöscht', true);

		const bill = await main.locator('tbody tr', { hasText: 'Alma Ahorn' }).innerText();
		check('Getränkeliste: Abrechnung je Person', /3,40/.test(bill), bill);
		await main.getByRole('button', { name: 'Kopieren' }).click();
		await boss.getByText('Abrechnung kopiert.').waitFor();
		const copied = await boss.evaluate(() => navigator.clipboard.readText());
		check('Getränkeliste: kopierte Abrechnung', /Alma Ahorn: 3,40.*2× Cola/.test(copied), copied);
		const [file] = await Promise.all([
			boss.waitForEvent('download'),
			main.getByRole('link', { name: 'Excel' }).click()
		]);
		const book = new ExcelJS.Workbook();
		await book.xlsx.readFile(await file.path());
		const rows: unknown[][] = [];
		book.worksheets[0].eachRow((r) => void rows.push((r.values as unknown[]).slice(1)));
		check(
			'Getränkeliste: Excel mit Betrag',
			rows.find((r) => r[0] === 'Alma Ahorn')?.at(-1) === 3.4,
			rows
		);

		const eva = await signIn(DEMO_PEOPLE[0].email);
		await eva.goto(`${BASE}/meine-getraenke?event=${demo}`);
		const stroke = eva.getByRole('button', { name: 'Strich machen' });
		await stroke.first().waitFor();
		await main.getByRole('button', { name: 'Liste schließen' }).click();
		await confirm('Schließen');
		await main.getByText('Liste geschlossen').waitFor();
		await stroke.first().waitFor({ state: 'detached' });
		check(
			'Getränkeliste: geschlossen, Knöpfe verschwinden bei allen',
			(await stroke.count()) === 0
		);
		await main.getByRole('button', { name: 'Wieder öffnen' }).click();
		await confirm('Öffnen');
		await stroke.first().waitFor();
		check('Getränkeliste: wieder offen', true);
		await boss.context().close();
		await eva.context().close();
	}

	// ---- Als andere Person anmelden und wieder beenden (Alma war oben schon angemeldet) ----
	{
		const boss = await signIn(ADMIN);
		await boss.goto(`${BASE}/personen?event=${demo}`);
		await boss.locator('main tbody tr', { hasText: 'Alma Ahorn' }).click();
		await boss.getByRole('button', { name: 'Als diese Person anmelden' }).click();
		await boss.locator('dialog.modal[open]').getByRole('button', { name: 'Anmelden' }).click();
		await boss.getByText('Du bist als').waitFor();
		await boss.getByText('Für Alma Ahorn').waitFor();
		check(
			'Als andere Person: nur die eigenen Ansichten in der Navigation',
			(await boss.getByRole('link', { name: 'Personen' }).count()) === 0
		);
		await boss.getByRole('button', { name: 'Beenden' }).click();
		await boss.getByRole('link', { name: 'Personen' }).waitFor();
		check('Als andere Person: beendet', (await boss.getByText('Du bist als').count()) === 0);
	}

	// ---- Rundgang: Angebot beim ersten Öffnen, danach nicht mehr ----
	{
		await page.goto(`${BASE}/gruppen?event=${demo}`);
		await page.getByRole('button', { name: 'Rundgang starten' }).click();
		const step = page.locator('.driver-popover');
		await step.waitFor();
		check(
			'Rundgang: erster Schritt',
			(await step.innerText()).includes('1 von 2'),
			await step.innerText()
		);
		await step.getByRole('button', { name: 'Weiter' }).click();
		await step.getByRole('button', { name: 'Fertig' }).click();
		await step.waitFor({ state: 'detached' });
		await page.reload();
		await page.locator('main h1').waitFor();
		await page.waitForTimeout(500);
		check(
			'Rundgang: danach nicht mehr angeboten',
			(await page.getByText('Neu hier?').count()) === 0
		);
		await page.goto(`${BASE}/orte?event=${demo}`);
		await page.getByRole('button', { name: 'Nein danke' }).click();
		await page.goto(`${BASE}/personen?event=${demo}`);
		await page.locator('main h1').waitFor();
		await page.waitForTimeout(500);
		check('Rundgang: abgelehnt gilt überall', (await page.getByText('Neu hier?').count()) === 0);
	}

	// ---- Slack-Versand: erst Test-Channel, dann echt mit Rückfrage ----
	await page.goto(`${BASE}/versand?event=${demo}`);
	await page.getByRole('button', { name: 'Nachrichten erstellen' }).click();
	const toCheck = page.getByRole('button', { name: /Zuordnung prüfen \d+/ });
	await toCheck.waitFor();
	// Unsicher: der leicht andere Name; nicht in Slack: die letzten zwei.
	check(
		'Versand: unsichere und fehlende Zuordnungen markiert',
		/Zuordnung prüfen 3/.test(await toCheck.innerText()),
		await toCheck.innerText()
	);
	await toCheck.click();
	const boxes = page.getByRole('checkbox', { name: /^An .* senden$/ });
	check(
		'Versand: unsichere Treffer starten abgewählt',
		(await boxes.count()) === 3 &&
			(await Promise.all((await boxes.all()).map((b) => b.isChecked()))).every((c) => !c)
	);
	await page.getByRole('button', { name: /^Alle \d+/ }).click();
	const testButton = page.getByRole('button', { name: /Nachrichten testen/ });
	// Eine Kopfnachricht und je Person eine im Thread
	const expected = 1 + Number.parseInt(await testButton.innerText());
	await testButton.click();
	for (let i = 0; i < 50 && (await sent()).length < expected; i++) await page.waitForTimeout(200);
	const test = await sent();
	check('Versand: Test schickt alle ausgewählten', test.length === expected, test.length);
	check(
		'Versand: Test geht nur in den Test-Channel',
		test.length > 0 && test.every((m) => m.channel === TEST_CHANNEL),
		test.map((m) => m.channel)
	);
	const [head, ...plans] = test;
	check(
		'Versand: Test als eine Nachricht, die Pläne im Thread',
		head?.text.includes('Test: Im echten Betrieb bekämen diese Nachricht') &&
			!head.thread_ts &&
			plans.length > 0 &&
			plans.every((m) => m.thread_ts && m.text.startsWith(':envelope: *An ')),
		test.map((m) => `${m.thread_ts ?? '-'} ${m.text.slice(0, 60)}`)
	);
	const almaPlan = plans.find((m) => m.text.includes(`*An ${alma.name}*`))?.text ?? '';
	check(
		'Versand: Verantwortliche mit Krone, eigene in der Übersicht',
		almaPlan.includes(`👑 Verantwortlich: ${alma.name}, ${DEMO_PEOPLE[1].name}`) &&
			almaPlan.includes('1× verantwortlich') &&
			/\n\n🕐 +\*/u.test(almaPlan) &&
			/\n\n🚌 +\*/u.test(almaPlan),
		almaPlan
	);
	check(
		'Versand: Tagespläne kommen von Agenda',
		test.every(
			(m) =>
				m.username === 'Agenda (TMK-Bot)' &&
				m.icon_url === 'https://cdn.dmun.de/cdn/maskottchen/agenda-kopf.png'
		),
		test.map((m) => m.username)
	);

	// Titel sind Text: Slack-Steuerzeichen erreichen niemanden
	{
		const { days: ds } = await must(admin, `query($e: Int!) { days(eventId: $e) { id } }`, {
			e: demo
		});
		await fetch(`${SLACK}/_reset`);
		for (const test of [true, false])
			await must(
				admin,
				`mutation($e: Int!, $d: Int!, $t: Boolean, $x: [SendEntry!]!) { sendMessages(eventId: $e, dayId: $d, test: $t, entries: $x) }`,
				{
					e: demo,
					d: ds[0].id,
					t: test,
					x: [
						{
							recipient: alma.name,
							slackId: FAKE_SLACK_USERS[0].id,
							text: 'Bier & <!channel> <@UDEMO002>'
						}
					]
				}
			);
		const texts = (await sent()).map((m) => m.text);
		check(
			'Versand: „<!channel>“ im Titel bleibt Text, im Test und echt',
			texts.filter((t) => t.includes('Bier &amp; &lt;!channel&gt; &lt;@UDEMO002&gt;')).length ===
				2 && !texts.some((t) => t.includes('<!channel>') || t.includes('<@')),
			texts
		);
	}

	// Wie gedacht: alles Unsichere vor dem echten Versand ausschließen.
	await toCheck.click();
	for (const box of await boxes.all()) await box.uncheck();
	// Von Hand gewählt: wird gespeichert und geht mit.
	await page.getByRole('button', { name: /^Alle \d+/ }).click();
	const kai = page
		.locator('li')
		.filter({ has: page.getByRole('checkbox', { name: 'An Kai Kiefer senden' }) });
	await kai.locator('summary').click();
	// Erst richtig, dann falsch, dann wieder das erste: gespeichert ist am Ende, was dasteht.
	for (const label of ['Kalle Kiefer', DEMO_PEOPLE[1].name, 'Kalle Kiefer']) {
		const stored = page.waitForResponse((r) =>
			(r.request().postData() ?? '').includes('setPersonSlack')
		);
		await kai.getByRole('combobox', { name: 'Slack-Konto' }).fill(label);
		await kai.getByRole('combobox').press('Enter');
		await stored;
		await page.waitForTimeout(100);
	}
	check(
		'Versand: Wahl von Hand nimmt die Person mit',
		await page.getByRole('checkbox', { name: 'An Kai Kiefer senden' }).isChecked()
	);
	const almaBox = page.getByRole('checkbox', { name: `An ${alma.name} senden` });
	await almaBox.uncheck();
	await page.getByRole('button', { name: 'Neu erstellen' }).click();
	await page.locator('button:has-text("Neu erstellen"):not(:has(.loading))').waitFor();
	check('Versand: „Neu erstellen“ behält, wer abgewählt ist', !(await almaBox.isChecked()));
	await almaBox.check();
	await fetch(`${SLACK}/_reset`);
	await page.getByRole('button', { name: 'Direktnachrichten' }).click();
	await page.getByRole('button', { name: /Nachrichten senden/ }).click();
	const modal = page.locator('.modal-open');
	check(
		'Versand: echt erst nach Rückfrage',
		(await modal.innerText()).includes('wirklich') && (await sent()).length === 0
	);
	await modal.getByRole('button', { name: 'Jetzt senden' }).click();
	// Gesendetes fällt aus der Liste; bleibt nichts mehr zu senden, ist alles durch.
	await page.getByRole('button', { name: /^0 Nachrichten/ }).waitFor();
	const live = await sent();
	const slackIds = new Set(FAKE_SLACK_USERS.map((u) => u.id));
	check(
		'Versand: echt nur an Slack-Konten der Personen',
		live.length > 0 && live.every((m) => slackIds.has(m.channel)),
		live.map((m) => m.channel)
	);
	check(
		'Versand: jede Person höchstens eine Nachricht',
		new Set(live.map((m) => m.channel)).size === live.length,
		live.map((m) => m.channel)
	);

	// Bestätigt: von Hand gewählt und sichere Treffer nach dem echten Versand, sonst nichts.
	const slackOf = async () =>
		new Map(
			(
				await must(admin, `query($e: Int!) { people(eventId: $e) { name email slackId } }`, {
					e: demo
				})
			).people.map((p: { name: string; slackId: string | null }) => [p.name, p.slackId])
		);
	const saved = await slackOf();
	const fakeId = (name: string) => FAKE_SLACK_USERS.find((u) => u.real_name === name)?.id;
	check(
		'Slack-Konten: nach echtem Versand gespeichert',
		saved.get('Kai Kiefer') === fakeId('Kalle Kiefer') &&
			saved.get(alma.name) === fakeId(alma.name) &&
			DEMO_PEOPLE.slice(-2).every((p) => saved.get(p.name) == null),
		Object.fromEntries(saved)
	);
	await page.getByRole('button', { name: 'Neu erstellen' }).click();
	await page.getByRole('button', { name: /Zuordnung prüfen 2/ }).waitFor();
	check('Slack-Konten: Gespeichertes zählt als sicher', true);
	// Andere E-Mail: die Bestätigung endet (vielleicht war es die falsche Person).
	const almaId = (
		await must(admin, `query($e: Int!) { people(eventId: $e) { id name } }`, { e: demo })
	).people.find((p: { name: string }) => p.name === alma.name).id;
	const setEmail = (email: string) =>
		must(
			admin,
			`mutation($i: Int!, $n: String!, $m: String) { updatePerson(id: $i, name: $n, email: $m) }`,
			{
				i: almaId,
				n: alma.name,
				m: email
			}
		);
	await setEmail('anders@example.invalid');
	const afterChange = await slackOf();
	await setEmail(alma.email);
	check('Slack-Konten: neue E-Mail löst die Bestätigung', afterChange.get(alma.name) == null);

	// ---- Veraltete Pläne: nach dem echten Versand ändert sich etwas für Alma ----
	const { days: sendDays } = await must(admin, `query($e: Int!) { days(eventId: $e) { id } }`, {
		e: demo
	});
	const [extra] = (
		await must(
			admin,
			`mutation($d: [Int!]!, $p: [ItemPerson!]) { createItem(dayIds: $d, people: $p, title: "Zusatztermin", time: "21:00") }`,
			{ d: [sendDays[0].id], p: [{ id: almaId }] }
		)
	).createItem;
	await page.goto(`${BASE}/versand?event=${demo}`);
	const notice = page.getByRole('region', { name: 'Veraltete Pläne' });
	await notice.waitFor();
	check(
		'Veraltete Pläne: genau Alma am ersten Tag',
		/1 Person hat einen veralteten Plan/.test(await notice.innerText()),
		await notice.innerText()
	);
	await notice.getByRole('button', { name: 'Änderungen erstellen' }).click();
	await page.getByText('1 mit Änderungen').waitFor();
	check(
		'Veraltete Pläne: ein Klick erstellt nur die Änderung, an die Personen',
		(await page.getByRole('checkbox', { name: 'An Alma Ahorn senden' }).isChecked()) &&
			(await page.getByRole('button', { name: /^1 Nachricht senden/ }).count()) === 1
	);
	await must(admin, `mutation($i: Int!) { deleteItem(id: $i) }`, { i: extra });

	// ---- Papierkorb und Verlauf ----
	await page.goto(`${BASE}/ablauf?event=${demo}`);
	// Breit steht er direkt da, schmal hinter „Mehr“
	const more = page.locator('summary[aria-label="Mehr"]');
	const binButton = page.getByRole('button', { name: 'Papierkorb' });
	await binButton.waitFor();
	check('Seitenkopf: breit ohne „Mehr“', !(await more.isVisible()));
	const bin = page.locator('.side-panel');
	await binButton.click();
	await bin.waitFor();
	await page.keyboard.press('Escape');
	await bin.waitFor({ state: 'detached' });
	await page.waitForTimeout(100);
	check(
		'Papierkorb: der Fokus geht an den Knopf zurück',
		await binButton.evaluate((b) => b === document.activeElement)
	);
	const wideSize = page.viewportSize()!;
	// Es zählt der Platz, nicht die Fensterbreite: dieselbe Breite reicht für Gruppen, für Personen nicht
	await page.setViewportSize({ width: 1024, height: 800 });
	for (const [view, direct] of [
		['gruppen', true],
		['personen', false]
	] as const) {
		await page.goto(`${BASE}/${view}?event=${demo}`);
		await (direct ? binButton : more).waitFor();
		await page.waitForTimeout(200);
		check(
			`Seitenkopf: ${view} bei 1024 px ${direct ? 'ohne' : 'mit'} „Mehr“`,
			(await binButton.isVisible()) === direct && (await more.isVisible()) !== direct
		);
	}
	await page.goto(`${BASE}/ablauf?event=${demo}`);
	await page.setViewportSize({ width: 320, height: 800 });
	check(
		'Seitenkopf: auf dem Handy scrollt nichts zur Seite',
		await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth)
	);
	await more.click();
	await binButton.click();
	await bin.waitFor();
	await page.setViewportSize(wideSize);
	await bin.getByText('Zusatztermin').waitFor();
	await bin.getByRole('button', { name: 'Wiederherstellen' }).first().click();
	await page.getByText('„Zusatztermin (Anreise)“ wiederhergestellt.').waitFor();
	await page.locator('main').getByText('Zusatztermin', { exact: true }).first().click();
	await page.getByText('Verlauf').click();
	await page.getByText('Wiederhergestellt').waitFor();
	const log = await page
		.locator('details', { has: page.locator('summary', { hasText: 'Verlauf' }) })
		.last()
		.locator('ol')
		.innerText();
	check(
		'Papierkorb: Programmpunkt zurück, Verlauf mit Anlegen, Löschen, Wiederherstellen',
		['Angelegt', 'Gelöscht', 'Wiederhergestellt'].every((t) => log.includes(t)),
		log
	);
	// Zurücksetzen: Uhrzeit über die API ändern, im Verlauf zurücknehmen
	await must(
		admin,
		`mutation($i: Int!, $d: Int!) { updateItem(id: $i, dayId: $d, title: "Zusatztermin", time: "21:30") }`,
		{ i: extra, d: sendDays[0].id }
	);
	await page.goto(`${BASE}/ablauf?event=${demo}`);
	await page.locator('main').getByText('Zusatztermin', { exact: true }).first().click();
	await page.getByText('Verlauf').click();
	await page
		.getByRole('button', { name: /zurücksetzen$/ })
		.first()
		.click();
	await page.locator('dialog.modal[open]').getByRole('button', { name: 'Zurücksetzen' }).click();
	await page.getByText(/zurückgesetzt\.$/).waitFor();
	const timeNow = (
		await must(admin, `query($d: Int!) { items(dayId: $d) { id time } }`, { d: sendDays[0].id })
	).items.find((i: { id: number }) => i.id === extra)?.time;
	check(
		'Verlauf: Zurücksetzen holt die alte Uhrzeit zurück',
		String(timeNow).startsWith('21:00'),
		timeNow
	);
	const timeField = page.locator('.side-panel input[type=time]').first();
	await page
		.waitForFunction(
			() =>
				document.querySelector<HTMLInputElement>('.side-panel input[type=time]')?.value === '21:00',
			undefined,
			{ timeout: 5000 }
		)
		.catch(() => {});
	check(
		'Verlauf: Panel bleibt offen und zeigt den neuen Stand',
		(await timeField.inputValue()) === '21:00' &&
			(await page.locator('.side-panel ol').innerText()).includes('Zurückgesetzt auf')
	);
	await must(admin, `mutation($i: Int!) { deleteItem(id: $i) }`, { i: extra });
	// Person samt Einteilungen: löschen und wiederherstellen (über die API)
	const bruno = DEMO_PEOPLE[1];
	const personRow = async () =>
		(
			await must(admin, `query($e: Int!) { people(eventId: $e) { id name assignments { id } } }`, {
				e: demo
			})
		).people.find((p: { name: string }) => p.name === bruno.name);
	const brunoBefore = await personRow();
	await must(admin, `mutation($i: Int!) { deletePerson(id: $i) }`, { i: brunoBefore.id });
	const { trash } = await must(admin, `query($e: Int!) { trash(eventId: $e) }`, { e: demo });
	const binEntry = trash.find((t: { label: string }) => t.label === bruno.name);
	await must(admin, `mutation($i: Int!, $e: Int!) { restoreFromTrash(id: $i, eventId: $e) }`, {
		i: binEntry.id,
		e: demo
	});
	const brunoAfter = await personRow();
	check(
		'Papierkorb: Person mit allen Einteilungen zurück',
		brunoAfter?.id === brunoBefore.id &&
			brunoAfter.assignments.length === brunoBefore.assignments.length &&
			brunoBefore.assignments.length > 0,
		{ before: brunoBefore?.assignments.length, after: brunoAfter?.assignments.length }
	);

	// ---- Druckansichten ----
	const { days: printDays } = await must(
		admin,
		`query($e: Int!) { days(eventId: $e) { id label } }`,
		{
			e: demo
		}
	);
	const { items: firstItems } = await must(
		admin,
		`query($d: Int!) { items(dayId: $d) { fromLocationId locationId } }`,
		{ d: printDays[0].id }
	);
	const route = firstItems.find((i: { fromLocationId: number | null }) => i.fromLocationId);
	const { createVehicle: vanId } = await must(
		admin,
		`mutation($e: Int!) { createVehicle(eventId: $e, name: "Druck-Bus", seats: 8, plate: "DM-UN 89") }`,
		{ e: demo }
	);
	const [tripId] = (
		await must(
			admin,
			`mutation($d: [Int!]!, $p: [ItemPerson!], $v: Int, $f: Int, $l: Int) { createItem(dayIds: $d, people: $p, title: "Druckfahrt", time: "22:00", vehicleId: $v, fromLocationId: $f, locationId: $l) }`,
			{
				d: [printDays[0].id],
				p: [
					{ id: almaId, driver: true },
					{ id: brunoAfter.id, driver: false }
				],
				v: vanId,
				f: route.fromLocationId,
				l: route.locationId
			}
		)
	).createItem;
	const printed = async (query: string) => {
		await page.goto(`${BASE}/druck?event=${demo}&${query}`);
		await page.getByText('auf eigener Seite').waitFor();
		return page.locator('.druck').innerText();
	};
	const vanSheet = await printed('art=fahrzeug');
	check(
		'Druck: Fahrzeugplan mit Kennzeichen, Fahrt und Fahrer*in',
		[
			'Druck-Bus',
			'DM-UN 89',
			'Druckfahrt',
			`Fahrer*in: ${DEMO_PEOPLE[0].name}`,
			`Mit: ${bruno.name}`
		].every((t) => vanSheet.includes(t)),
		vanSheet
	);
	await page.locator('fieldset label').first().getByRole('checkbox').uncheck();
	check(
		'Druck: abgewählter Tag fällt weg',
		!(await page.locator('.druck').innerText()).includes('Druckfahrt')
	);
	const almaSheet = await printed(`art=person&id=${almaId}`);
	check(
		'Druck: persönlicher Plan nur dieser Person, mit „Fahrer*in“',
		almaSheet.includes(DEMO_PEOPLE[0].name) &&
			almaSheet.includes('Fahrer*in') &&
			!almaSheet.includes(bruno.name) &&
			(await page.locator('article').count()) === 1,
		almaSheet
	);
	const roomSheets = await printed('art=ort');
	check(
		'Druck: Raumplan mit Abfahrt der Fahrt',
		roomSheets.includes('Druckfahrt') && roomSheets.includes('Abfahrt nach')
	);
	await must(admin, `mutation($i: Int!) { deleteItem(id: $i) }`, { i: tripId });
	await must(admin, `mutation($i: Int!) { deleteVehicle(id: $i) }`, { i: vanId });

	// ---- Ablaufplan nach Fahrzeug: als Text und als Vorschlag ----
	{
		await page.goto(`${BASE}/ablauf?event=${demo}&tag=${printDays[0].id}&ansicht=liste`);
		const main = page.locator('main');
		await main.getByText('Pressearbeit').first().waitFor();
		const search = page.getByRole('combobox', { name: 'Programmpunkt, Ort, Person, Fahrzeug' });
		await search.fill('bus 1');
		await main.getByText('Pressearbeit').first().waitFor({ state: 'detached' });
		check(
			'Ablaufplan: Textsuche findet das Fahrzeug',
			(await main.getByText('Shuttle zum Tagungszentrum').count()) > 0
		);
		await page.keyboard.press('Enter');
		await page.waitForURL(/filter=f\d+/);
		await main.getByRole('button', { name: /^Bus 1.* entfernen$/ }).waitFor();
		check(
			'Ablaufplan: nach Fahrzeug gefiltert',
			(await main.getByText('Shuttle zum Tagungszentrum').count()) > 0 &&
				(await main.getByText('Abholung am Bahnhof').count()) === 0 &&
				(await main.getByText('Pressearbeit').count()) === 0
		);
	}

	// ---- Namen als Links: Lagebild -> Ablaufplan, auf die Person gefiltert; „Zurück“ stellt alles wieder her ----
	await page.goto(`${BASE}/lage?event=${demo}&tag=${printDays[0].id}&ansicht=wege`);
	await page.getByRole('button', { name: 'Liste', exact: true }).click();
	await page.getByRole('combobox', { name: 'Nach Person oder Gruppe filtern' }).fill('Presse');
	await page.keyboard.press('Enter');
	const wege = page.locator('main');
	await wege.getByRole('button', { name: 'Presse entfernen' }).waitFor();
	await page.waitForURL(/filter=g\d+/);
	const lageUrl = page.url();
	await wege.getByRole('link', { name: 'Kai Kiefer', exact: true }).first().click();
	await page.waitForURL(/\/ablauf\?.*filter=p\d+/);
	await wege.getByRole('button', { name: 'Kai Kiefer entfernen' }).waitFor();
	check(
		'Namen: Klick öffnet den Ablaufplan am selben Tag',
		page.url().includes(`tag=${printDays[0].id}`)
	);
	await page.goBack();
	await wege.getByRole('button', { name: 'Presse entfernen' }).waitFor();
	check('Namen: „Zurück“ stellt Ansicht und Filter wieder her', page.url() === lageUrl, page.url());

	// ---- Kalender: ziehen, Rand ziehen, zurücknehmen, Karte, zwei Spalten ----
	{
		const day = printDays[0].id;
		const times = async (title: string) =>
			(
				await must(admin, `query($d: Int!) { items(dayId: $d) { title time endTime } }`, { d: day })
			).items
				.filter((i: { title: string }) => i.title === title)
				.map((i: { time: string; endTime: string | null }) =>
					[i.time, i.endTime].map((t) => t?.slice(0, 5)).join('–')
				)[0];
		await page.goto(`${BASE}/ablauf?event=${demo}&tag=${day}`);
		await page.locator('main').getByText('Bus 1 (').first().waitFor();
		check('Ablaufplan: Fahrzeug mit Symbol', (await page.locator('main .ph-bus').count()) > 0);
		await page.goto(`${BASE}/ablauf?event=${demo}&tag=${day}&ansicht=kalender`);
		const box = page.locator('.calendar-item', { hasText: 'Pressearbeit' });
		await box.waitFor();
		const before = await times('Pressearbeit');
		// line: genau auf der Rahmenlinie oben
		const pull = async (from: 'middle' | 'bottom' | 'top' | 'line', by: number, cancel = false) => {
			await box.scrollIntoViewIfNeeded();
			const b = (await box.boundingBox())!;
			const y = b.y + { middle: b.height / 2, bottom: b.height - 3, top: 4, line: 0.5 }[from];
			await page.mouse.move(b.x + 40, y);
			await page.mouse.down();
			await page.mouse.move(b.x + 40, y + by / 2, { steps: 3 });
			await page.mouse.move(b.x + 40, y + by, { steps: 3 });
			if (cancel) await page.keyboard.press('Escape');
			await page.mouse.up();
		};
		await pull('middle', 96, true);
		await page.waitForTimeout(300);
		check('Kalender: Esc bricht das Ziehen ab', (await times('Pressearbeit')) === before);
		check(
			'Kalender: Ziehen öffnet den Punkt nicht',
			(await page.locator('.side-panel').count()) === 0
		);
		await pull('middle', 96);
		await page.getByText('„Pressearbeit“ ist jetzt').waitFor();
		check(
			'Kalender: um eine Stunde verschoben',
			(await times('Pressearbeit')) === '14:30–',
			await times('Pressearbeit')
		);
		await page.getByRole('button', { name: 'Rückgängig' }).first().click();
		await page.getByText('„Pressearbeit“ ist wieder').waitFor();
		check(
			'Kalender: Rückgängig',
			(await times('Pressearbeit')) === before,
			await times('Pressearbeit')
		);
		await page.locator('.calendar-item', { hasText: '13:30' }).waitFor();
		await pull('bottom', 48);
		await page.getByText('„Pressearbeit“ ist jetzt 13:30–14:30').waitFor();
		check('Kalender: am unteren Rand verlängert', (await times('Pressearbeit')) === '13:30–14:30');
		await page.getByRole('button', { name: 'Rückgängig' }).first().click();
		await page.waitForFunction(
			() =>
				![...document.querySelectorAll('.calendar-item')].some((e) =>
					e.textContent!.includes('14:30')
				)
		);
		// Ohne Endzeit: oben ziehen setzt Beginn und Ende
		for (const from of ['top', 'line'] as const) {
			await pull(from, -48);
			// Auf den Stand warten, nicht auf die Meldung: die vom Durchgang davor steht noch da
			for (let i = 0; i < 25 && (await times('Pressearbeit')) === before; i++)
				await page.waitForTimeout(200);
			check(
				`Kalender: nach oben verlängert (${from})`,
				(await times('Pressearbeit')) === '13:00–14:00',
				await times('Pressearbeit')
			);
			await page.getByRole('button', { name: 'Rückgängig' }).first().click();
			for (let i = 0; i < 25 && (await times('Pressearbeit')) !== before; i++)
				await page.waitForTimeout(200);
			await page.locator('.calendar-item', { hasText: /13:30\s+Presse/ }).waitFor();
		}
		await page.mouse.move(5, 5);
		await box.hover();
		const card = page.getByRole('tooltip');
		await card.waitFor({ timeout: 4000 });
		check(
			'Kalender: Karte nennt die Verantwortlichen',
			(await card.innerText()).includes('Verantwortlich: Ella Esche')
		);
		await page.mouse.move(5, 5);

		// Zoom: gleiche Punkte höher, bleibt nach dem Neuladen; Farben nach Ort und Gruppe mit Legende
		const height = async () => (await box.boundingBox())!.height;
		const normal = await height();
		await page.getByRole('button', { name: 'Größer', exact: true }).click();
		await page.waitForTimeout(200);
		const bigger = await height();
		await page.reload();
		await box.waitFor();
		await page.waitForTimeout(200);
		check(
			'Kalender: Zoom vergrößert und bleibt gemerkt',
			bigger > normal && Math.abs((await height()) - bigger) < 1,
			[normal, bigger, await height()]
		);
		await page.getByRole('button', { name: 'Kleiner', exact: true }).click();
		const legend = page.locator('main ul', { hasText: 'Kräftiger heißt' }).locator('li');
		const colorsBy = async (name: string) => {
			await page
				.getByRole('group', { name: 'Farbe nach' })
				.or(page.getByRole('radiogroup', { name: 'Farbe nach' }))
				.getByText(name, { exact: true })
				.click();
			await page.waitForTimeout(200);
			return legend.evaluateAll((all) =>
				all.slice(0, -1).map((li) => ({
					name: li.textContent!.trim(),
					color: getComputedStyle(li.querySelector('span')!).backgroundColor
				}))
			);
		};
		const places = await colorsBy('Ort');
		check(
			'Kalender: Farben nach Ort, je Ort eine eigene',
			['Jugendherberge Lindenhof', 'Tagungszentrum am See'].every((n) =>
				places.some((l) => l.name === n)
			) && new Set(places.map((l) => l.color)).size === places.length,
			places
		);
		const teams = await colorsBy('Gruppe');
		check(
			'Kalender: Farben nach Gruppe',
			teams.some((l) => l.name === 'Presse') &&
				new Set(teams.map((l) => l.color)).size === teams.length,
			teams
		);
		await colorsBy('Art');

		// Neuer Punkt während des Plenums: Eingeteilte sind markiert, „Nur freie“ blendet sie aus
		await page.getByRole('button', { name: 'Programmpunkt', exact: true }).click();
		const draft = page.locator('.side-panel');
		await draft.getByLabel('Von').fill('10:00');
		await draft.getByLabel('Bis').fill('11:00');
		const alma10 = draft.locator('li', { hasText: alma.name });
		await alma10.getByText('Plenum').waitFor();
		const everyone = await draft.locator('li input[type=checkbox]').count();
		await draft.getByLabel('Nur freie').check();
		await alma10.waitFor({ state: 'detached' });
		check(
			'Einteilen: Belegte markiert, „Nur freie“ blendet sie aus',
			(await draft.locator('li input[type=checkbox]').count()) < everyone
		);
		await draft.getByRole('button', { name: 'Schließen' }).first().click();
		const leave = page.locator('dialog.modal[open]');
		await leave.waitFor();
		await leave.locator('.modal-action button').last().click();
		await draft.waitFor({ state: 'detached' });

		await page.getByRole('button', { name: 'Nebeneinander' }).click();
		const cols = page.locator('main section');
		for (const [n, who] of [
			[0, 'Logistik'],
			[1, 'Kai Kiefer']
		] as const) {
			await cols.nth(n).getByRole('combobox').fill(who);
			await page.keyboard.press('Enter');
			await cols
				.nth(n)
				.getByRole('button', { name: `${who} entfernen` })
				.waitFor();
		}
		const freeText = await page.getByText('Beide Seiten frei:').locator('..').innerText();
		check(
			'Kalender: gemeinsame freie Zeit',
			freeText.includes('12:30–12:45, 13:15–13:30'),
			freeText
		);
		await page.waitForURL(/rechts=p\d+/);
		await page.reload();
		await cols.nth(1).getByRole('button', { name: 'Kai Kiefer entfernen' }).waitFor();
		check('Kalender: zwei Spalten stehen in der URL', true);
	}

	// ---- Eine Farbe je Art, schlanker Kopf, Leiste auf dem Handy ----
	{
		const day = printDays[0].id;
		await page.goto(`${BASE}/ablauf?event=${demo}&tag=${day}&ansicht=liste`);
		const pill = (title: string) =>
			page
				.locator('main li button:visible', { hasText: title })
				.first()
				.locator('span.rounded-full')
				.first()
				.evaluate((e) => getComputedStyle(e).backgroundColor);
		await page.getByText('Spülen').first().waitFor();
		const [event, chore, trip] = [
			await pill('Plenum'),
			await pill('Spülen'),
			await pill('Shuttle zum Tagungszentrum')
		];
		await page.goto(`${BASE}/ablauf?event=${demo}&tag=${day}&ansicht=kalender`);
		const legend = page.locator('main ul', { hasText: 'Kräftiger heißt' }).locator('li');
		await legend.first().waitFor();
		const shown = Object.fromEntries(
			await legend.evaluateAll((all) =>
				all
					.slice(0, -1)
					.map((li) => [
						li.textContent!.trim(),
						getComputedStyle(li.querySelector('span')!).backgroundColor
					])
			)
		);
		check(
			'Farben: Liste und Kalender gleich, je Art eine eigene',
			shown.Termin === event &&
				shown.Aufgabe === chore &&
				shown.Shuttle === trip &&
				new Set([event, chore, trip]).size === 3,
			{ event, chore, trip, shown }
		);

		await page.goto(`${BASE}/personen?event=${demo}`);
		await page.locator('main h1').waitFor();
		const text = 'Das Team dieses Jahrgangs.';
		const hiddenFirst = !(await page.getByText(text).isVisible());
		await page.getByRole('button', { name: "So funktioniert's" }).click();
		check(
			'Kopf: Beschreibung und Hilfe erst hinter dem „?“',
			hiddenFirst && (await page.getByText(text).isVisible())
		);

		const eva = await signIn(DEMO_PEOPLE[0].email);
		await eva.setViewportSize({ width: 390, height: 600 });
		await eva.goto(`${BASE}/plan`);
		const strip = eva.getByRole('group', { name: 'Tag' });
		await strip.waitFor();
		// Der Kopf misst mit den geladenen Schriften neu, ob „Mehr“ nötig ist
		await eva.waitForLoadState('networkidle');
		await eva.evaluate(() => document.fonts.ready);
		const y = async (l: ReturnType<typeof eva.locator>) => (await l.boundingBox())!.y;
		// Anwesenheit und Kalender-Abo: im Seitenkopf, schmal hinter „Mehr“, je ein Seitenpanel
		for (const [name, title] of [
			['Anwesenheit', 'Meine Anwesenheit'],
			['Kalender-Abo', 'Kalender-Abo']
		]) {
			const button = eva.getByRole('button', { name, exact: true });
			if (!(await button.isVisible())) await eva.locator('summary[aria-label="Mehr"]').click();
			await button.click();
			const panel = eva.locator('.side-panel');
			await panel.getByRole('heading', { name: title, exact: true }).waitFor();
			await eva.keyboard.press('Escape');
			await panel.waitFor({ state: 'detached' });
		}
		check('Mein Plan: Anwesenheit und Kalender-Abo aus dem Seitenkopf', true);
		const ask = 'Wann bist du da?';
		const asked = await eva.getByText(ask).isVisible();
		await eva.getByRole('button', { name: 'Ich bin die ganze Zeit da' }).click();
		await eva.reload();
		await strip.waitFor();
		check(
			'Mein Plan: fragt nach der Anwesenheit, bis sie beantwortet ist',
			asked && (await eva.getByText(ask).count()) === 0
		);
		const wim = await signIn(DEMO_PEOPLE[19].email);
		await wim.goto(`${BASE}/plan`);
		await wim.getByText('Für Wim Wacholder').waitFor();
		check(
			'Mein Plan: keine Frage, wenn schon etwas eingetragen ist',
			(await wim.getByText(ask).count()) === 0
		);
		await wim.context().close();
		// Ganz unten auf der Seite geht die Liste nach oben auf, statt hinter der Leiste zu enden
		await eva.getByRole('button', { name: 'Anreise' }).click();
		await eva.locator('summary', { hasText: 'Mitfahrende' }).first().click();
		const add = eva.getByRole('combobox', { name: 'Person hinzufügen' }).first();
		await add.click();
		const suggestions = (await eva.getByRole('listbox').boundingBox())!;
		const quick = await y(eva.getByRole('navigation', { name: 'Schnellzugriff' }));
		check(
			'Handy: Auswahlliste ganz sichtbar',
			suggestions.y >= 0 && suggestions.y + suggestions.height <= quick,
			{ suggestions, quick }
		);
		await add.press('Escape');
		await eva.evaluate(() => scrollTo(0, 450));
		await eva.waitForTimeout(200);
		check('Tage bleiben beim Scrollen oben', Math.abs(await y(strip)) < 1, await y(strip));
		const bar = eva.getByRole('navigation', { name: 'Schnellzugriff' });
		check('Handy: ohne Rolle zwei Ansichten unten', (await bar.getByRole('link').count()) === 2);
		await bar.getByRole('link', { name: 'Getränke' }).click();
		await eva.waitForURL(/meine-getraenke/);
		await eva.getByRole('heading', { name: 'Meine Getränke' }).waitFor();
		const box = (await bar.boundingBox())!;
		check('Handy: Leiste steht unten am Rand', Math.abs(box.y + box.height - 600) < 1, box);
		await eva.context().close();
	}

	// ---- Die Demodaten haben zu jeder Planungswarnung einen Fall, einer ist stummgeschaltet ----
	{
		const { lagebild } = await must(
			admin,
			`query($d: Int!) { lagebild(dayId: $d, today: "2089-01-01", minutes: 0) }`,
			{ d: printDays[1].id }
		);
		const all = lagebild.warnings as { kind: WarningKind; muted: boolean }[];
		const missing = PLANNING_KINDS.filter((k) => !all.some((w) => w.kind === k && !w.muted));
		check('Demodaten: jede Warnungsart kommt vor', !missing.length, missing);
		check('Demodaten: eine Warnung ist stummgeschaltet', all.filter((w) => w.muted).length === 1);
	}

	// ---- Mindestbesetzung und Checkliste vor dem Versand ----
	{
		const chore = async () =>
			(
				await must(
					admin,
					`query($d: Int!) { items(dayId: $d) { id title needed assignments { personId } } }`,
					{ d: printDays[1].id }
				)
			).items.find((i: { title: string }) => i.title === 'Getränke auffüllen') as {
				id: number;
				needed: number | null;
				assignments: unknown[];
			};
		const panel = page.locator('.side-panel');
		await page.goto(`${BASE}/ablauf?event=${demo}&tag=${printDays[1].id}`);
		await page.locator('main').getByText('Getränke auffüllen').last().click();
		await panel.getByText('Es fehlen noch 2 Personen.').waitFor();
		check(
			'Mindestbesetzung: Vorschlag füllt auf, was fehlt',
			await panel.getByRole('button', { name: '2 Personen vorschlagen' }).isVisible()
		);
		const boxes = await panel
			.locator('li input')
			.evaluateAll((all) => all.map((b) => (b as HTMLInputElement).checked));
		check(
			'Programmpunkt: Eingeteilte stehen oben',
			boxes[0] && boxes.lastIndexOf(true) < boxes.indexOf(false),
			boxes
		);
		const more = panel.locator('summary', { hasText: 'Weitere Angaben' });
		await more.click();
		await panel.getByLabel('Zeit-Hinweis').fill('nach dem Essen');
		await more.click();
		check(
			'Programmpunkt: zugeklappt nennt „Weitere Angaben“, was eingetragen ist',
			(await more.innerText()).includes('„nach dem Essen“')
		);
		await panel.getByLabel('Benötigte Personen').fill('3');
		await panel.getByText('Es fehlt noch eine Person.').waitFor();
		await panel.getByRole('button', { name: 'Speichern' }).click();
		await panel.waitFor({ state: 'detached' });
		const saved = await chore();
		check('Mindestbesetzung: gespeichert', saved.needed === 3, saved);
		for (const needed of [0, 1000]) {
			const res = await gql(
				admin,
				`mutation($i: Int!, $d: Int!, $n: Int) { updateItem(id: $i, dayId: $d, title: "Getränke auffüllen", needed: $n) }`,
				{ i: saved.id, d: printDays[1].id, n: needed }
			);
			check(`Mindestbesetzung: ${needed} wird abgelehnt`, !!res.errors, res);
		}
		await page.goto(`${BASE}/versand?event=${demo}&tag=${printDays[1].id}`);
		const list = page.getByRole('region', { name: 'Vor dem Versand' });
		await list.getByText('Vor dem Versand prüfen').waitFor();
		check(
			'Checkliste: nennt Warnungen und was fehlt',
			(await list.getByText(/wichtige Warnungen/).isVisible()) &&
				(await list.getByText(/Es fehlen noch Personen \(1\)/).isVisible()),
			await list.innerText()
		);
		await list.getByRole('link', { name: /wichtige Warnungen: ansehen/ }).click();
		await page.waitForURL(new RegExp(`/ablauf\\?.*tag=${printDays[1].id}`));
		check('Checkliste: „Ansehen“ öffnet den Tag im Ablaufplan', true);
	}

	// ---- Suche über alles, Duplizieren, Warnungen nach Art ----
	{
		const search = page.getByRole('dialog', { name: 'Suche' });
		const field = search.getByRole('combobox');
		const panel = page.locator('.side-panel');
		// Direkt nach dem Laden hört die Seite noch nicht auf Tasten: drücken, bis die Suche da ist.
		const openSearch = async () => {
			for (let i = 0; i < 20 && !(await field.isVisible()); i++) {
				await page.keyboard.press('Control+k');
				await field.waitFor({ timeout: 500 }).catch(() => {});
			}
		};
		const find = async (text: string) => {
			await openSearch();
			await field.fill(text);
			await search.getByRole('option').first().waitFor();
		};
		await page.goto(`${BASE}/orte?event=${demo}`);
		await page.locator('main h1').waitFor();
		await find('spul');
		const hit = search.getByRole('option', { name: /Spülen/ }).first();
		const where = await hit.innerText();
		check('Suche: Programmpunkt mit Tag und Uhrzeit', /\d\d:\d\d/.test(where), where);
		await page.keyboard.press('Enter');
		await panel.waitFor();
		check(
			'Suche: Enter öffnet den Punkt an seinem Tag',
			new URL(page.url()).pathname === '/ablauf' &&
				(await panel.getByLabel('Titel', { exact: true }).last().inputValue()).includes('Spülen'),
			page.url()
		);

		// Von diesem Punkt aus: auf zwei Tage duplizieren
		const title = await panel.getByLabel('Titel', { exact: true }).last().inputValue();
		const from = Number(new URL(page.url()).searchParams.get('tag'));
		const others = printDays.filter((d: { id: number }) => d.id !== from).slice(0, 2);
		const itemsOf = async (dayId: number) =>
			(
				await must(
					admin,
					`query($d: Int!) { items(dayId: $d) { id title assignments { personId } } }`,
					{
						d: dayId
					}
				)
			).items.filter((i: { title: string }) => i.title === title);
		const before = await Promise.all(others.map((d: { id: number }) => itemsOf(d.id)));
		const [source] = await itemsOf(from);
		await panel.getByRole('button', { name: 'Duplizieren' }).click();
		await panel.getByText('An welchen Tagen anlegen?').waitFor();
		const create = panel.getByRole('button', { name: 'Anlegen', exact: true });
		check('Duplizieren: ohne Tag geht es nicht', await create.isDisabled());
		for (const d of others) await panel.getByLabel(d.label, { exact: true }).check();
		await create.click();
		await panel.waitFor({ state: 'detached' });
		const after = await Promise.all(others.map((d: { id: number }) => itemsOf(d.id)));
		const added = after.flatMap((list, n) =>
			list.filter((i: { id: number }) => !before[n].some((b: { id: number }) => b.id === i.id))
		);
		check(
			'Duplizieren: an beiden Tagen, mit denselben Personen, das Original bleibt',
			added.length === others.length &&
				added.every((i) => i.assignments.length === source.assignments.length) &&
				(await itemsOf(from)).length === 1,
			added
		);
		for (const i of added)
			await must(admin, `mutation($i: Int!) { deleteItem(id: $i) }`, { i: i.id });

		await find(alma.name);
		await search.getByRole('option', { name: alma.name }).click();
		await panel.waitFor();
		check('Suche: Person öffnet ihren Eintrag', new URL(page.url()).pathname === '/personen');
		await openSearch();
		await field.fill('gibtesnicht');
		await search.getByText('Nichts gefunden').waitFor();
		await page.keyboard.press('Escape');
		await search.waitFor({ state: 'detached' });
		check('Suche: Esc schließt nur die Suche', await panel.isVisible());

		// Teammitglied ohne Rolle: keine Suche
		const eva = await signIn(DEMO_PEOPLE[0].email);
		await eva.goto(`${BASE}/plan`);
		// Steht der Plan da, läuft die Seite: Er kommt erst im Browser.
		await eva.getByText(`Für ${DEMO_PEOPLE[0].name}`).waitFor();
		await eva.keyboard.press('Control+k');
		await eva.waitForTimeout(500);
		check(
			'Suche: ohne Rolle gibt es sie nicht',
			(await eva.getByRole('dialog', { name: 'Suche' }).count()) === 0 &&
				(await eva.getByRole('button', { name: 'Suchen' }).count()) === 0
		);
		await eva.context().close();
	}

	// ---- Lagebild: Schnittmenge, Bänder, Fahrzeugsuche, Symbol, Druck je Tag ----
	{
		const day = printDays[0].id;
		const lage = (view: string) =>
			page.goto(`${BASE}/lage?event=${demo}&tag=${day}&ansicht=${view}`);
		await lage('belegung');
		const cells = page.locator('main td button');
		await cells.first().click();
		await cells.nth(1).click();
		await cells.nth(2).click();
		const both = await page.locator('main section[aria-live]').innerText();
		check(
			'Personen je Ort: Schnittmenge oder „Keine Überschneidung“',
			/in allen gewählten Feldern|Keine Überschneidung/.test(both),
			both
		);
		await lage('wege');
		// Die Bänder stehen zuerst da
		await page.locator('main button[aria-expanded]').first().click();
		check(
			'Wege: Band aufgeklappt',
			(await page.locator('main button[aria-expanded="true"]').count()) === 1
		);
		await lage('fahrzeuge');
		await page.locator('main figure').waitFor();
		const search = page.locator('main').getByRole('combobox');
		await search.fill('MU 892');
		await page.keyboard.press('Enter');
		await page.keyboard.press('Escape');
		await page.getByRole('button', { name: /Bus 2.*entfernen/ }).waitFor();
		const rest = await page.locator('main').innerText();
		check('Fahrzeuge: Suche nach Kennzeichen', !rest.includes('DS-MU 891'), rest);
		await page.getByRole('button', { name: /Bus 2.*entfernen/ }).click();
		await page.keyboard.press('Escape');
		await page.getByRole('button', { name: 'Fahrzeuge bearbeiten' }).click();
		await page.getByLabel('Symbol von Bus 2').selectOption('taxi');
		await page.waitForTimeout(800);
		const { vehicles } = await must(
			admin,
			`query($e: Int!) { vehicles(eventId: $e) { id name seats icon } }`,
			{ e: demo }
		);
		const bus = vehicles.find((v: { name: string }) => v.name === 'Bus 2');
		check('Fahrzeuge: Symbol gespeichert', bus?.icon === 'taxi', vehicles);
		await must(
			admin,
			`mutation($i: Int!, $s: Int!) { updateVehicle(id: $i, name: "Bus 2", seats: $s, plate: "DS-MU 892", icon: "bus") }`,
			{ i: bus.id, s: bus.seats }
		);
		await page.goto(`${BASE}/druck?event=${demo}&art=fahrzeug`);
		await page.locator('.blatt h1').first().waitFor();
		const byDay = await page.locator('.blatt h1').allInnerTexts();
		await page.getByRole('button', { name: 'Ein Blatt je Fahrzeug' }).click();
		const byVehicle = await page.locator('.blatt h1').allInnerTexts();
		check(
			'Druck: je Tag oder je Fahrzeug',
			byDay[0].startsWith('Anreise') && byVehicle.includes('Bus 1'),
			{ byDay, byVehicle }
		);
	}

	// ---- Personen-Panel: Slack-Konto und Gruppen ----
	const kaiRow = (
		await must(admin, `query($e: Int!) { people(eventId: $e) { id name } }`, { e: demo })
	).people.find((p: { name: string }) => p.name === 'Kai Kiefer');
	await page.goto(`${BASE}/personen?event=${demo}&offen=${kaiRow.id}`);
	const personPanel = page.locator('[role="dialog"]');
	await personPanel.getByText('Kalle Kiefer').waitFor();
	check('Personen: gespeichertes Slack-Konto im Panel', true);
	{
		const field = personPanel.getByRole('combobox', { name: 'Slack-Konto wählen' });
		await field.click();
		const list = personPanel.getByRole('listbox');
		const [f, l, p] = await Promise.all(
			[field, list, personPanel].map(async (x) => (await x.boundingBox())!)
		);
		check(
			'Personen: Slack-Konten gehen unter dem Feld auf, im Panel',
			l.x >= p.x && l.x + l.width <= p.x + p.width && l.y >= f.y + f.height,
			{ f, l, p }
		);
		await field.press('Enter');
		await field.press('Escape');
		await list.waitFor({ state: 'detached' });
		check(
			'Personen: Enter ohne Eingabe wählt nichts, Esc schließt nur die Liste',
			(await personPanel.getByText('Kalle Kiefer').isVisible()) &&
				(await page.getByText('gespeichert.').count()) === 0
		);
	}
	const groupsOf = async () =>
		(
			await must(
				admin,
				`query($e: Int!) { groups(eventId: $e) { id name members { personId } } }`,
				{
					e: demo
				}
			)
		).groups as { id: number; name: string; members: { personId: number }[] }[];
	const newGroup = (await groupsOf()).find(
		(g) => !g.members.some((m) => m.personId === kaiRow.id)
	)!;
	await personPanel.getByRole('checkbox', { name: newGroup.name, exact: true }).check();
	await personPanel.getByRole('button', { name: 'Speichern' }).click();
	await personPanel.waitFor({ state: 'detached' });
	check(
		'Personen: Gruppe im Panel zugeordnet',
		(await groupsOf())
			.find((g) => g.id === newGroup.id)!
			.members.some((m) => m.personId === kaiRow.id)
	);
	await must(
		admin,
		`mutation($g: Int!, $p: Int!) { setGroupMember(groupId: $g, personId: $p, member: false) }`,
		{
			g: newGroup.id,
			p: kaiRow.id
		}
	);

	// ---- Veranstaltung kopieren ----
	type Day = { id: number; date: string | null };
	const planOf = async (e: number) => {
		const { days: ds } = await must(admin, `query($e: Int!) { days(eventId: $e) { id date } }`, {
			e
		});
		let items = 0;
		let assigned = 0;
		for (const d of ds as Day[]) {
			const r = await must(admin, `query($d: Int!) { items(dayId: $d) { assignments { id } } }`, {
				d: d.id
			});
			items += r.items.length;
			assigned += r.items.reduce(
				(n: number, i: { assignments: unknown[] }) => n + i.assignments.length,
				0
			);
		}
		const { people: ps } = await must(admin, `query($e: Int!) { people(eventId: $e) { email } }`, {
			e
		});
		return { days: ds as Day[], items, assigned, people: ps as { email: string | null }[] };
	};
	const original = await planOf(demo);
	await page.goto(`${BASE}/daten?event=${demo}`);
	await page
		.locator('main li', { hasText: 'ausgewählt' })
		.getByRole('button', { name: 'Kopieren' })
		.click();
	const copyPanel = page.locator('[role="dialog"]').filter({ hasText: 'Kopie von' }).last();
	await copyPanel.getByLabel('Jahr', { exact: true }).fill(String(DEMO_YEAR + 1));
	await copyPanel.getByText('Personen mitkopieren').click();
	await copyPanel.getByRole('button', { name: 'Kopie anlegen' }).click();
	await copyPanel.waitFor({ state: 'detached' });
	const findCopy = async (year: number, kind: string) =>
		(await must(admin, `{ events { id year kind } }`)).events.find(
			(e: { year: number; kind: string }) => e.year === year && e.kind === kind
		)?.id as number | undefined;
	const nextYear = await findCopy(DEMO_YEAR + 1, 'konferenz');
	const copied = nextYear ? await planOf(nextYear) : null;
	const shiftedBy = (a: string | null, b: string | null) =>
		a && b ? (Date.parse(b) - Date.parse(a)) / 86_400_000 : null;
	check(
		'Kopie ins nächste Jahr: Tage um 52 Wochen verschoben, alle Punkte und Einteilungen',
		!!copied &&
			copied.days.length === original.days.length &&
			copied.days.every((d, i) => shiftedBy(original.days[i].date, d.date) === 364) &&
			copied.items === original.items &&
			copied.assigned > 0 &&
			copied.assigned <= original.assigned,
		{
			original: { ...original, people: original.people.length },
			copied: copied && { ...copied, people: copied.people.length }
		}
	);
	check(
		'Kopie ins nächste Jahr: Personen nur mit Namen',
		!!copied &&
			copied.people.length === original.people.length &&
			copied.people.every((p) => !p.email)
	);
	const { copyEvent: same } = await must(
		admin,
		`mutation($s: Int!) { copyEvent(sourceId: $s, days: 0, withPeople: false, project: "dmun", year: ${DEMO_YEAR}, kind: "vbt") { id } }`,
		{ s: demo }
	);
	const sameCopy = await planOf(same.id);
	check(
		'Kopie im selben Jahrgang ohne Personen: Plan ohne Einteilungen',
		sameCopy.items === original.items && sameCopy.assigned === 0,
		sameCopy
	);
	// Eine zweite Kopie in dasselbe Jahr verdoppelt weder Jahrgangsgruppen noch geteilte Orte
	const { createGroup: shared } = await must(
		admin,
		`mutation($e: Int!) { createGroup(eventId: $e, name: "Check-Jahrgang") { id } }`,
		{ e: demo }
	);
	const { createLocation: sharedPlace } = await must(
		admin,
		`mutation($e: Int!) { createLocation(eventId: $e, name: "Check-Ort") { id } }`,
		{ e: demo }
	);
	await must(
		admin,
		`mutation($g: Int!, $l: Int!) { setGroupScope(id: $g, scope: "year") setLocationScope(id: $l, scope: "year") }`,
		{ g: shared.id, l: sharedPlace.id }
	);
	const twice: number[] = [];
	for (const kind of ['konferenz', 'vbt'])
		twice.push(
			(
				await must(
					admin,
					`mutation($s: Int!, $k: String!) { copyEvent(sourceId: $s, days: 0, withPeople: true, project: "dmun", year: ${DEMO_YEAR + 6}, kind: $k) { id } }`,
					{ s: demo, k: kind }
				)
			).copyEvent.id
		);
	const there = await must(
		admin,
		`query($e: Int!) { groups(eventId: $e) { name } locations(eventId: $e) { name } }`,
		{ e: twice[1] }
	);
	const named = (list: { name: string }[], name: string) =>
		list.filter((x) => x.name === name).length;
	check(
		'Kopie: zwei nacheinander verdoppeln nichts Geteiltes',
		named(there.groups, 'Check-Jahrgang') === 1 && named(there.locations, 'Check-Ort') === 1,
		there
	);
	await must(admin, `mutation($g: Int!, $l: Int!) { deleteGroup(id: $g) deleteLocation(id: $l) }`, {
		g: shared.id,
		l: sharedPlace.id
	});
	for (const id of [same.id, nextYear, ...twice].filter(Boolean))
		await must(admin, `mutation($i: Int!) { deleteEvent(id: $i) }`, { i: id });

	// ---- Nachricht zur Fahrt: kommt von Ping (Testmodus, von Hand ausgelöst) ----
	const { days } = await must(admin, `query($e: Int!) { days(eventId: $e) { id } }`, { e: demo });
	const trips = (
		await Promise.all(
			days.map(async (d: { id: number }) =>
				(
					await must(admin, `query($d: Int!) { items(dayId: $d) { id fromLocationId } }`, {
						d: d.id
					})
				).items.filter((i: { fromLocationId: number | null }) => i.fromLocationId)
			)
		)
	).flat();
	await must(
		admin,
		`mutation($e: Int!) { setShuttleSlack(eventId: $e, mode: "test", leadMinutes: 10) }`,
		{
			e: demo
		}
	);
	// „Meldungen testen“: im Testmodus alles in den Test-Channel, auch mit eingetragenem Orga-Channel
	const orga = (channel: string) =>
		gql(
			admin,
			`mutation($e: Int!, $c: String!) { setShuttleAlertChannel(eventId: $e, channel: $c) }`,
			{ e: demo, c: channel }
		);
	check('Orga-Channel: ohne den Bot abgewiesen', !!(await orga('CPRESSE')).errors);
	check('Orga-Channel: mit dem Bot gespeichert', !(await orga('CVORSTAND')).errors);
	await page.goto(`${BASE}/lage?event=${demo}&tag=${printDays[0].id}`);
	await page.getByRole('button', { name: 'Einstellungen' }).click();
	await fetch(`${SLACK}/_reset`);
	await page.getByRole('button', { name: 'Meldungen testen' }).click();
	await page.getByText(/^\d+ gesendet$/).waitFor();
	const alerts = await sent();
	check(
		'Meldungen testen: eine Nachricht von Ping, nur in den Test-Channel',
		alerts.length === 1 &&
			alerts[0].channel === TEST_CHANNEL &&
			alerts[0].username === 'Ping (TMK-Bot)' &&
			alerts[0].text.startsWith('Test: '),
		alerts
	);
	await orga('');
	await fetch(`${SLACK}/_reset`);
	const sendTrip = (i: number) =>
		must(admin, `mutation($i: Int!) { sendShuttleTest(itemId: $i, kind: "trip") }`, { i });
	await sendTrip(trips[0].id);
	const tripSent = await sent();
	// Angekündigte Fahrt gelöscht, einzeln und mit ihrem Tag: die Nachricht sagt es
	const { createDay: goneDay } = await must(
		admin,
		`mutation($e: Int!) { createDay(eventId: $e, label: "Entfällt", date: "2089-03-20", planning: false) { id } }`,
		{ e: demo }
	);
	const { locations: ends } = await must(
		admin,
		`query($e: Int!) { locations(eventId: $e) { id } }`,
		{ e: demo }
	);
	const { createItem: gone } = await must(
		admin,
		`mutation($d: [Int!]!, $p: [ItemPerson!], $f: Int, $t: Int) { a: createItem(dayIds: $d, people: $p, title: "Check-Fahrt A", time: "08:00", fromLocationId: $f, locationId: $t) createItem(dayIds: $d, people: $p, title: "Check-Fahrt B", time: "09:00", fromLocationId: $f, locationId: $t) }`,
		{ d: [goneDay.id], p: [{ id: almaId }], f: ends[0].id, t: ends[1].id }
	).then((r) => ({ createItem: [r.a[0], r.createItem[0]] as number[] }));
	for (const id of gone) await sendTrip(id);
	await fetch(`${SLACK}/_reset`);
	const cancelled = async (n: number) => {
		for (let i = 0; i < 25 && (await sent()).length < n; i++) await page.waitForTimeout(200);
		const all = await sent();
		return (
			all.length === n &&
			all.every((m) => m.method === 'chat.update' && m.text.includes('Diese Fahrt entfällt'))
		);
	};
	await must(admin, `mutation($i: Int!) { deleteItem(id: $i) }`, { i: gone[0] });
	check('Fahrten: gelöscht, die Nachricht sagt „entfällt“', await cancelled(1), await sent());
	await must(admin, `mutation($i: Int!) { deleteDay(id: $i) }`, { i: goneDay.id });
	check('Fahrten: auch mit dem Tag gelöscht', await cancelled(2), await sent());
	await must(
		admin,
		`mutation($e: Int!) { setShuttleSlack(eventId: $e, mode: "off", leadMinutes: 10) }`,
		{
			e: demo
		}
	);
	const trip = tripSent;
	check(
		'Fahrten: Nachricht kommt von Ping',
		trip.length > 0 &&
			trip.every(
				(m) =>
					m.username === 'Ping (TMK-Bot)' &&
					m.icon_url === 'https://cdn.dmun.de/cdn/maskottchen/ping-kopf.png'
			),
		trip.map((m) => m.username)
	);

	// ---- Import: Export der Demo in eine neue Veranstaltung ----
	const xlsx = Buffer.from(
		await (await request(admin, `${BASE}/api/export?eventId=${demo}`)).arrayBuffer()
	);
	const { createEvent: target } = await must(
		admin,
		`mutation($y: Int!) { createEvent(project: "dmun", year: $y, kind: "konferenz") { id } }`,
		{ y: DEMO_YEAR - 1 }
	);
	const readFile = async () => {
		await page.goto(`${BASE}/daten?event=${target.id}`);
		await page.getByRole('button', { name: 'Import starten' }).click();
		await page.locator('input[type=file]').setInputFiles({
			name: 'demo.xlsx',
			mimeType: 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet',
			buffer: xlsx
		});
		await page.getByRole('button', { name: 'Einlesen' }).click();
	};
	try {
		await readFile();
		const summary = page.getByText(/\d+ Tage, \d+ Programmpunkte/);
		await summary.waitFor();
		check(
			'Import: Vorschau erkennt Tage, Punkte und Personen',
			(await summary.innerText()).startsWith(
				`3 Tage, ${original.items} Programmpunkte, ${DEMO_PEOPLE.length} neue Personen`
			),
			await summary.innerText()
		);
		await page.getByRole('button', { name: 'Importieren', exact: true }).click();
		await page.getByRole('button', { name: 'Fertig' }).waitFor();
		const { people } = await must(admin, `query($e: Int!) { people(eventId: $e) { id } }`, {
			e: target.id
		});
		check('Import: Personen angelegt', people.length === DEMO_PEOPLE.length, people.length);
		check(
			'Import: unbekannte Fahrzeuge werden genannt',
			await page.getByText(/Fahrzeuge gibt es hier nicht.*Bus 1/s).isVisible()
		);
		for (const name of ['Bus 1', 'Bus 2', 'Mietwagen'])
			await must(
				admin,
				`mutation($e: Int!, $n: String!) { createVehicle(eventId: $e, name: $n, seats: 9) }`,
				{ e: target.id, n: name }
			);
		await readFile();
		await page.getByRole('button', { name: 'Importieren', exact: true }).click();
		await page.getByRole('button', { name: 'Fertig' }).waitFor();
		const driven = async (eventId: number) =>
			(
				await must(admin, `query($e: Int!) { days(eventId: $e) { items { title vehicleId } } }`, {
					e: eventId
				})
			).days
				.flatMap((d: { items: { title: string; vehicleId: number | null }[] }) => d.items)
				.filter((i: { vehicleId: number | null }) => i.vehicleId != null).length as number;
		const [got, want] = [await driven(target.id), await driven(demo)];
		check('Import: Fahrten behalten ihr Fahrzeug', got > 0 && got === want, { got, want });
		// Noch einmal ohne die Spalte: Der Verlust steht da, bevor etwas gespeichert ist.
		const loss = await must(
			admin,
			`mutation($e: Int!, $p: JSON!) { importMasterplan(eventId: $e, payload: $p) }`,
			{
				e: target.id,
				p: {
					days: (
						await must(admin, `query($e: Int!) { days(eventId: $e) { label } }`, { e: target.id })
					).days.map((d: { label: string }) => ({
						label: d.label,
						date: null,
						hasFrom: true,
						items: []
					})),
					groups: [],
					locations: [],
					people: [],
					replaceExistingDays: true
				}
			}
		);
		check(
			'Import: fehlende Spalte „Fahrzeug“ fragt nach',
			JSON.stringify(loss).includes('verlieren ihr Fahrzeug') && (await driven(target.id)) === got,
			loss
		);
		check(
			'Import: Programmpunkte, die in der Tabelle fehlen, fragen nach',
			JSON.stringify(loss).includes('Programmpunkte stehen nicht in der Tabelle und fallen weg.'),
			loss
		);
	} finally {
		await must(admin, `mutation($id: Int!) { deleteEvent(id: $id) }`, { id: target.id });
	}

	// ---- Personen: Speichern ändert nur, was hier geändert wurde ----
	{
		const alma2 = (await must(
			admin,
			`query($e: Int!) { groups(eventId: $e) { id members { personId } } }`,
			{
				e: demo
			}
		)) as { groups: { id: number; members: { personId: number }[] }[] };
		const groupsOf = (list: typeof alma2) =>
			list.groups.filter((g) => g.members.some((m) => m.personId === almaId)).length;
		// Gruppen kommen erst, wenn die Leiste über den Link schon offen ist
		await page.route('**/api/graphql', async (route) => {
			if (/\bgroups/.test(route.request().postData() ?? ''))
				await new Promise((r) => setTimeout(r, 1500));
			await route.continue();
		});
		await page.goto(`${BASE}/personen?event=${demo}&offen=${almaId}`);
		const panel = page.locator('.side-panel');
		await panel.waitFor();
		await page.waitForTimeout(2000);
		await page.unroute('**/api/graphql');
		// Jemand anderes ändert inzwischen die E-Mail
		await setEmail('inzwischen@example.invalid');
		await panel.getByLabel(/nicht fahren/).check();
		await panel.getByRole('button', { name: 'Speichern' }).click();
		await panel.waitFor({ state: 'detached' });
		const now = (await must(
			admin,
			`query($e: Int!) { groups(eventId: $e) { id members { personId } } people(eventId: $e) { id email noDriving } }`,
			{ e: demo }
		)) as typeof alma2 & { people: { id: number; email: string; noDriving: boolean }[] };
		check(
			'Personen: Gruppen bleiben beim Speichern',
			groupsOf(alma2) > 0 && groupsOf(now) === groupsOf(alma2),
			[groupsOf(alma2), groupsOf(now)]
		);
		const saved = now.people.find((p) => p.id === almaId)!;
		check(
			'Personen: fremde Änderung bleibt, eigene ist da',
			saved.noDriving && saved.email === 'inzwischen@example.invalid',
			saved
		);
		await must(
			admin,
			`mutation($i: Int!, $m: String) { updatePerson(id: $i, email: $m, noDriving: false) }`,
			{ i: almaId, m: alma.email }
		);
	}

	// ---- Zwei gleich lautende Warnungen an einem Punkt lassen den Kalender nicht abstürzen ----
	{
		const day = printDays[0].id;
		const twins: number[] = [];
		for (let i = 0; i < 3; i++)
			twins.push(
				(
					await must(
						admin,
						`mutation($d: [Int!]!, $p: [ItemPerson!]) { createItem(dayIds: $d, people: $p, title: "Check-Zwilling", time: "22:00", endTime: "22:30") }`,
						{ d: [day], p: [{ id: almaId }] }
					)
				).createItem[0]
			);
		await page.goto(`${BASE}/ablauf?event=${demo}&tag=${day}&ansicht=kalender`);
		await page.locator('.calendar-item', { hasText: 'Check-Zwilling' }).first().hover();
		await page.waitForTimeout(700);
		check('Kalender: gleich lautende Warnungen', !pageErrors.length, pageErrors);
		for (const i of twins) await must(admin, `mutation($i: Int!) { deleteItem(id: $i) }`, { i });
	}

	// ---- KI-Zugang: in der Liste sehen, trennen, wieder zulassen ----
	await page.goto(`${BASE}/ki-zugang`);
	check(
		'KI-Zugang: Adresse des Servers',
		(await page.locator('input[readonly]').inputValue()).endsWith('/mcp')
	);
	// Ein Assistent, der sich bei GUARD angemeldet hat
	const initialize = async () =>
		(
			await fetch(`${BASE}/mcp`, {
				method: 'POST',
				headers: {
					authorization: `Bearer ${await assistantToken(ADMIN, { client: 'check-flows' })}`,
					'content-type': 'application/json',
					accept: 'application/json, text/event-stream'
				},
				body: JSON.stringify({
					jsonrpc: '2.0',
					id: 1,
					method: 'initialize',
					params: {
						protocolVersion: '2025-06-18',
						capabilities: {},
						clientInfo: { name: 'Check-Flows', version: '1' }
					}
				})
			})
		).status;
	check('KI-Zugang: Assistent verbunden', (await initialize()) === 200);
	await page.reload();
	const row = page.locator('main li', { hasText: 'Check-Flows' });
	await row.getByRole('button', { name: 'Trennen' }).click();
	await page.locator('dialog.modal[open]').getByRole('button', { name: 'Trennen' }).click();
	const again = row.getByRole('button', { name: 'Wieder zulassen' });
	await again.waitFor();
	check('KI-Zugang: getrennt', (await initialize()) === 403);
	await again.click();
	await row.getByRole('button', { name: 'Trennen' }).waitFor();
	check('KI-Zugang: wieder zugelassen', (await initialize()) === 200);

	// ---- Rollen: mehrere auf einmal (Gruppe + eingefügte Adresse), danach wieder entzogen ----
	{
		const { roles, events: evs } = await must(
			admin,
			`{ roles { id name } events { id editionId } }`
		);
		const lesen = roles.find((r: { name: string }) => r.name === 'Lesen');
		const edition = evs.find((e: { id: number }) => e.id === demo).editionId as number;
		const bad = await gql(
			admin,
			`mutation($r: Int!, $ed: Int) { createRoleAssignments(emails: ["neu.person@example.invalid", "kaputt"], roleId: $r, editionId: $ed) }`,
			{ r: lesen.id, ed: edition }
		);
		const ofRole = async () =>
			(
				await must(admin, `{ roleAssignments { id email roleId editionId } }`)
			).roleAssignments.filter(
				(a: { roleId: number; editionId: number | null }) =>
					a.roleId === lesen.id && a.editionId === edition
			) as { id: number; email: string }[];
		check(
			'Rollen: ungültige Adresse stoppt alles und wird genannt',
			JSON.stringify(bad.errors ?? '').includes('kaputt') &&
				!(await ofRole()).some((a) => a.email === 'neu.person@example.invalid'),
			bad.errors
		);
		const ui = await signIn(ADMIN);
		await ui.goto(`${BASE}/rollen?event=${demo}`);
		await ui.getByRole('button', { name: 'Rolle zuweisen' }).click();
		const panel = ui.locator('.side-panel');
		await panel.getByRole('combobox').nth(0).selectOption({ label: 'Lesen' });
		await panel
			.getByRole('combobox')
			.nth(1)
			.selectOption({ label: `DMUN ${DEMO_YEAR}` });
		await panel.getByRole('button', { name: /Logistik/ }).click();
		await panel
			.getByLabel(/Weitere E-Mails/)
			.fill('neu.person@example.invalid\n"Zweite Person" <Zweite.Person@example.invalid>');
		const save = panel.getByRole('button', { name: /Personen zuweisen/ });
		const label = await save.innerText();
		await save.click();
		await ui.getByText(/„Lesen“ \d+ Personen zugewiesen/).waitFor();
		await ui.context().close();
		const given = await ofRole();
		const emails = given.map((a) => a.email);
		check(
			'Rollen: Gruppe und eingefügte Adressen auf einmal',
			emails.includes('neu.person@example.invalid') &&
				emails.includes('zweite.person@example.invalid') &&
				given.length >= 4 &&
				label.startsWith(`${given.length} `),
			[label, emails]
		);
		for (const a of given)
			await gql(admin, `mutation($id: Int!) { deleteRoleAssignment(id: $id) }`, { id: a.id });
	}

	// ---- Import aus Slack: in einer eigenen Veranstaltung (DMUN 2093), danach gelöscht ----
	const { createEvent: imp } = await must(
		admin,
		`mutation { createEvent(project: "dmun", year: 2093, kind: "konferenz") { id } }`
	);
	try {
		await must(
			admin,
			`mutation($e: Int!) { createPerson(eventId: $e, name: "Alma Ahorn", email: "alma.ahorn@example.invalid") { id } }`,
			{ e: imp.id }
		);
		const { createGroup: orga } = await must(
			admin,
			`mutation($e: Int!) { createGroup(eventId: $e, name: "Orga") { id } }`,
			{ e: imp.id }
		);
		const { slackChannels } = await must(admin, `query($e: Int!) { slackChannels(eventId: $e) }`, {
			e: imp.id
		});
		check(
			'Slack-Import: Channels mit privaten',
			slackChannels.some((c: { id: string }) => c.id === IMPORT_CHANNEL) &&
				slackChannels.some((c: { private: boolean }) => c.private),
			slackChannels
		);
		const ui = await signIn(ADMIN);
		await ui.goto(`${BASE}/personen?event=${imp.id}`);
		await ui.getByRole('button', { name: 'Aus Slack' }).click();
		await ui.getByRole('button', { name: /orga-team/ }).click();
		await ui.getByRole('heading', { name: /^Neu/ }).waitFor();
		const panel = await ui.locator('.side-panel').innerText();
		check(
			'Slack-Import: Vorschau mit Umstellung auf @dmun.de, Bot und Deaktivierte übersprungen',
			panel.includes('ida.ilex@') && /Übersprungen\s*2/.test(panel) && panel.includes('Schon da'),
			panel.slice(0, 600)
		);
		await ui.getByLabel('Auch zu einer Gruppe hinzufügen').selectOption({ label: 'Orga' });
		await ui.getByRole('button', { name: /Personen importieren/ }).click();
		await ui.getByText(/aus #orga-team importiert/).waitFor();
		await ui.context().close();

		const { people: imported } = await must(
			admin,
			`query($e: Int!) { people(eventId: $e) { id name email slackId } }`,
			{ e: imp.id }
		);
		const person = (name: string) => imported.find((p: { name: string }) => p.name === name);
		check(
			'Slack-Import: neu mit @dmun.de und Slack-Konto',
			person('Ida Ilex')?.email === 'ida.ilex@dmun.de' &&
				person('Ida Ilex')?.slackId === 'UNEW001' &&
				person('Nora Nuss')?.email === 'n.nuss@dmun.de',
			[person('Ida Ilex'), person('Nora Nuss')]
		);
		check(
			'Slack-Import: schon da wird nur verknüpft, Bot und Deaktivierte fehlen',
			person('Alma Ahorn')?.email === 'alma.ahorn@example.invalid' &&
				!!person('Alma Ahorn')?.slackId &&
				!person('Umfrage-Bot') &&
				!person('Rita Robinie'),
			person('Alma Ahorn')
		);
		const { groups } = await must(
			admin,
			`query($e: Int!) { groups(eventId: $e) { id members { personId } } }`,
			{
				e: imp.id
			}
		);
		const members = (groups.find((g: { id: number }) => g.id === orga.id)?.members ?? []).map(
			(m: { personId: number }) => m.personId
		);
		check(
			'Slack-Import: alle in der Gruppe, auch wer schon da war',
			members.includes(person('Ida Ilex')?.id) && members.includes(person('Alma Ahorn')?.id),
			members.length
		);
	} finally {
		await gql(admin, `mutation($id: Int!) { deleteEvent(id: $id) }`, { id: imp.id });
	}
	check('Keine Fehler auf den Seiten', !pageErrors.length, pageErrors);
} catch (e) {
	if (pageErrors.length) console.log('Seitenfehler:', pageErrors);
	const pages = browser.contexts().flatMap((c) => c.pages());
	for (const [i, p] of pages.entries()) {
		const shot = `${tmpdir()}/check-flows-fehler-${i + 1}.png`;
		await p.screenshot({ path: shot, fullPage: true }).catch(() => {});
		console.log(`Abbruch, Bildschirm: ${shot} (${p.url()})`);
	}
	throw e;
} finally {
	await browser.close();
}
if (failed()) {
	console.log(`\n${failed()} Prüfung(en) fehlgeschlagen`);
	process.exit(1);
}
console.log('\nalle Ablauf-Prüfungen ok');
