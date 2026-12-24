// Browser-Tests für Panels und Eingabefelder: nichts Getipptes geht verloren, nichts schließt sich von
// selbst. Legt DMUN 2097 mit Testnamen an und löscht es wieder:
//   bun --env-file=.env.oidc scripts/check-panels.ts [http://localhost:8888]
import { chromium, type Page, type Route } from 'playwright-core';
import { ADMIN, BASE, check, failed, login, must, signInOn } from './devSession';

const browser = await chromium.launch({ executablePath: process.env.CHROMIUM_PATH });
const admin = await login(ADMIN);
const { createEvent: event } = await must(
	admin,
	`mutation { createEvent(project: "dmun", year: 2097, kind: "konferenz") { id } }`
);
const e = event.id as number;
const errors: string[] = [];
const signIn = async (email: string) => {
	const page = await (
		await browser.newContext({ locale: 'de-DE', viewport: { width: 1440, height: 1100 } })
	).newPage();
	page.setDefaultTimeout(10_000);
	page.on('pageerror', (x) => errors.push(x.message.split('\n')[0]));
	await signInOn(page, email);
	return page;
};
// Antworten auf GraphQL-Anfragen mit diesem Feld anders behandeln (verzögern, abbrechen …)
const intercept = (page: Page, field: string, handle: (r: Route) => Promise<unknown>) =>
	page.route('**/api/graphql**', async (r) => {
		const asked = `${r.request().url()} ${r.request().postData() ?? ''}`;
		await (asked.includes(field) ? handle(r) : r.fallback());
	});

try {
	const add = async (field: string, name: string, args = '') =>
		(
			await must(
				admin,
				`mutation($e: Int!, $n: String!) { x: ${field}(eventId: $e, name: $n${args}) { id } }`,
				{ e, n: name }
			)
		).x.id as number;
	const anna = await add('createPerson', 'Panel Anna', ', email: "panel.anna@example.invalid"');
	const ben = await add('createPerson', 'Panel Ben');
	await add('createPerson', 'Panel Cem');
	for (const n of ['Panel-Gruppe A', 'Panel-Gruppe B']) await add('createGroup', n);
	const start = await add('createLocation', 'Panel-Ort A', ', lat: 53.5, lng: 10.0');
	const goal = await add('createLocation', 'Panel-Ort B', ', lat: 53.6, lng: 10.1');
	const vehicle = async (n: string) =>
		(
			await must(
				admin,
				`mutation($e: Int!, $n: String!) { createVehicle(eventId: $e, name: $n, seats: 8) }`,
				{ e, n }
			)
		).createVehicle as number;
	const busA = await vehicle('Panel-Bus A');
	const busB = await vehicle('Panel-Bus B');
	const day = async (label: string, date: string) =>
		(
			await must(
				admin,
				`mutation($e: Int!, $l: String!, $d: String!) { createDay(eventId: $e, label: $l, date: $d) { id } }`,
				{ e, l: label, d: date }
			)
		).createDay.id as number;
	const day1 = await day('Erster', '2097-03-13');
	const day2 = await day('Zweiter', '2097-03-14');
	const item = async (args: string, people: number[] = []) =>
		(
			await must(
				admin,
				`mutation($d: [Int!]!, $p: [ItemPerson!]) { createItem(dayIds: $d, people: $p, ${args}) }`,
				{ d: [day1], p: people.map((id) => ({ id })) }
			)
		).createItem[0] as number;
	const talk = await item('title: "Panel-Termin", time: "10:00", endTime: "11:00"', [anna, ben]);
	await item('title: "Panel-Gleichzeitig", time: "10:30", endTime: "11:30"', [anna]);
	const ride = `fromLocationId: ${start}, locationId: ${goal}`;
	const trip = await item(`title: "Panel-Fahrt", time: "12:00", ${ride}`, [anna, ben]);
	const night = await item(`title: "Panel-Nachtfahrt", time: "23:50", ${ride}`, [anna]);

	const page = await signIn(ADMIN);
	const main = page.locator('main');
	const panel = page.locator('.side-panel');
	const ask = page.locator('dialog[open], .modal-open');
	const open = async (view: string, query = '') => {
		await page.goto(`${BASE}/${view}?event=${e}${query}`);
		await main.waitFor();
	};
	const answerWith = (name: string) => ask.getByRole('button', { name }).click();

	// ---- Während das Speichern noch läuft, ein anderes Panel öffnen: das bleibt offen ----
	for (const [view, field, first, second] of [
		['personen', 'updatePerson', 'Panel Anna', 'Panel Ben'],
		['gruppen', 'renameGroup', 'Panel-Gruppe A', 'Panel-Gruppe B'],
		['orte', 'updateLocation', 'Panel-Ort A', 'Panel-Ort B']
	]) {
		await open(view);
		await main.getByText(first, { exact: true }).first().click();
		const name = panel.locator('input').first();
		await name.fill(`${first}x`);
		let release = () => {};
		const held = new Promise<void>((done) => (release = done));
		await intercept(page, field, async (r) => {
			const answer = await r.fetch();
			await held;
			await r.fulfill({ response: answer });
		});
		const answered = page.waitForResponse((r) =>
			`${r.request().url()} ${r.request().postData()}`.includes(field)
		);
		await panel.getByRole('button', { name: 'Speichern' }).click();
		await main.getByText(second, { exact: true }).first().click();
		await page.waitForFunction(
			(n) => document.querySelector<HTMLInputElement>('.side-panel input')?.value === n,
			second
		);
		release();
		await answered;
		await page.waitForTimeout(500);
		check(
			`${view}: fertiges Speichern schließt das nächste Panel nicht`,
			(await panel.count()) === 1 && (await name.inputValue()) === second,
			await panel.allInnerTexts()
		);
		await page.unroute('**/api/graphql**');
	}

	// ---- Anlegen scheitert: Name und Häkchen bleiben stehen ----
	await open('gruppen');
	await main.getByRole('button', { name: 'Gruppe', exact: true }).click();
	await panel.locator('input').first().fill('Panel-Gruppe B');
	await panel.getByRole('checkbox', { name: 'Panel Cem' }).check();
	await panel.getByRole('button', { name: 'Anlegen' }).click();
	await page.locator('[data-sonner-toast]').first().waitFor();
	check(
		'Gruppe: vergebener Name lässt das Panel offen, samt Häkchen',
		(await panel.locator('input').first().inputValue()) === 'Panel-Gruppe B' &&
			(await panel.getByRole('checkbox', { name: 'Panel Cem' }).isChecked())
	);

	// ---- Fahrzeuge: Neuladen nach dem Speichern der einen Zeile lässt die getippte stehen ----
	await open('lage', `&tag=${day1}&ansicht=fahrzeuge`);
	await main.getByRole('button', { name: 'Fahrzeuge bearbeiten' }).click();
	await main.getByLabel('Sitzplätze von Panel-Bus A').fill('5');
	await intercept(page, 'updateVehicle', async (r) => {
		await page.waitForTimeout(700);
		await r.continue();
	});
	const reloaded = page.waitForResponse(async (r) =>
		(await r.text().catch(() => '')).includes('"seats":5')
	);
	await main.getByLabel('Sitzplätze von Panel-Bus A').press('Tab');
	const typed = main.getByLabel('Kennzeichen von Panel-Bus B');
	await typed.fill('HH-X 7');
	await reloaded;
	await page.waitForTimeout(300);
	check('Fahrzeuge: Getipptes übersteht das Neuladen', (await typed.inputValue()) === 'HH-X 7');
	await page.unroute('**/api/graphql**');

	// ---- Einstellungen: ein geleertes Zahlenfeld speichert keine 0 ----
	const lateMinutes = async () =>
		(
			await must(
				admin,
				`query($d: Int!) { lagebild(dayId: $d, today: "2097-03-13", minutes: 0) }`,
				{
					d: day1
				}
			)
		).lagebild.lateMinutes as number;
	const before = await lateMinutes();
	await open('lage', `&tag=${day1}`);
	await main.getByRole('button', { name: 'Einstellungen' }).click();
	const late = panel.getByRole('spinbutton').first();
	await late.fill('');
	await late.press('Tab');
	await page.waitForTimeout(400);
	check(
		'Einstellungen: geleertes Feld behält seinen Wert',
		before > 0 && (await late.inputValue()) === String(before) && (await lateMinutes()) === before,
		[before, await late.inputValue()]
	);

	// ---- Personenauswahl: Enter wählt aus, nie ab ----
	const openItem = async (id: number) => {
		await open('ablauf', `&tag=${day1}&offen=${id}`);
		await panel.waitFor();
	};
	await openItem(talk);
	const search = panel.getByPlaceholder(/suchen|Name/i).last();
	await search.fill('Panel Ben');
	await search.press('Enter');
	check(
		'Personenauswahl: Enter lässt Eingeteilte eingeteilt',
		await panel.getByRole('checkbox', { name: 'Panel Ben' }).isChecked()
	);

	// ---- Duplizieren nimmt den Stand von jetzt ----
	await must(
		admin,
		`mutation($i: Int!, $d: Int!) { updateItem(id: $i, dayId: $d, title: "Panel-Termin", time: "10:00", endTime: "11:45") }`,
		{ i: talk, d: day1 }
	);
	await main.getByText('11:45').filter({ visible: true }).first().waitFor();
	await panel.getByRole('button', { name: 'Duplizieren' }).click();
	await panel.getByRole('button', { name: 'Anlegen' }).waitFor();
	check(
		'Duplizieren: mit der inzwischen geänderten Zeit',
		(await panel.locator('input[type=time]').nth(1).inputValue()) === '11:45'
	);

	// ---- Ankunft nach Mitternacht (die Route kommt sonst von einem fremden Dienst) ----
	await intercept(page, 'drivingRoute', (r) =>
		r.fulfill({ json: { data: { drivingRoute: { duration: 1800, distance: 20_000 } } } })
	);
	await openItem(night);
	await panel.getByRole('button', { name: 'Als Ankunft übernehmen' }).click();
	const arrival = await panel.locator('input[type=time]').nth(1).inputValue();
	check('Ankunft nach Mitternacht: 00:20 statt 23:59', arrival === '00:20', arrival);
	await page.unroute('**/api/graphql**');

	// ---- Aufteilen: von Hand Umgesetztes nur nach Rückfrage verwerfen ----
	await openItem(trip);
	await panel.getByRole('button', { name: /aufteilen$/i }).click();
	for (const n of ['Panel-Bus A', 'Panel-Bus B'])
		await panel.getByRole('checkbox', { name: new RegExp(n) }).check();
	await panel
		.getByRole('button', { name: /fährt Panel-Bus A$/ })
		.first()
		.click();
	await page.keyboard.press('Escape');
	check(
		'Aufteilen: Schließen fragt nach',
		await ask
			.getByText('Ungespeicherte Änderungen verwerfen?')
			.waitFor()
			.then(
				() => true,
				() => false
			)
	);
	await answerWith('Weiter bearbeiten');
	check('Aufteilen: „Weiter bearbeiten“ lässt es offen', (await panel.count()) === 1);

	// ---- Teilfahrt duplizieren: eine ganze Fahrt, ohne „(1/2)“ ----
	const { splitTrip: parts } = await must(
		admin,
		`mutation($i: Int!, $p: [SplitPartInput!]!) { splitTrip(itemId: $i, parts: $p) }`,
		{
			i: trip,
			p: [
				{ vehicleId: busA, personIds: [anna], driverIds: [] },
				{ vehicleId: busB, personIds: [ben], driverIds: [] }
			]
		}
	);
	const second = await signIn(ADMIN);
	await second.goto(`${BASE}/ablauf?event=${e}&tag=${day1}&offen=${parts[0]}`);
	const copy = second.locator('.side-panel');
	await copy.getByRole('button', { name: 'Duplizieren' }).click();
	await copy.getByRole('button', { name: 'Anlegen' }).waitFor();
	const title = await copy.getByLabel('Programmpunkt', { exact: true }).last().inputValue();
	check('Teilfahrt duplizieren: Titel ohne Nummer', title === 'Panel-Fahrt', title);

	// ---- Warnungen im Ablaufplan: Termine sind Links, stummschalten und zurückholen ----
	{
		await second.goto(`${BASE}/ablauf?event=${e}&tag=${day1}`);
		const box = second.locator('main [data-tour=warnungen]');
		await box.locator('summary').first().click();
		const row = box.locator('li', { hasText: 'Panel-Gleichzeitig' });
		for (const name of ['Panel-Termin', 'Panel-Gleichzeitig']) {
			await row.getByRole('link', { name: `„${name}“` }).click();
			await copy.waitFor();
			const got = await copy.getByLabel('Programmpunkt', { exact: true }).last().inputValue();
			check(`Warnung: Link öffnet „${name}“`, got === name, got);
			await second.keyboard.press('Escape');
			await copy.waitFor({ state: 'detached' });
		}
		await row.getByRole('button', { name: 'Diese Warnung stummschalten' }).click();
		await row.waitFor({ state: 'detached' });
		await box.getByText('Stummgeschaltet: 1').click();
		await box.getByRole('button', { name: 'Wieder anzeigen' }).click();
		await row.waitFor();
		check('Warnung: stumm und wieder da', (await box.getByText('Stummgeschaltet').count()) === 0);

		// „Lösen“ trägt aus und lässt sich zurücknehmen
		await row.getByRole('button', { name: 'Lösen' }).click();
		await row
			.getByRole('group', { name: 'Panel-Termin' })
			.getByRole('link', { name: /^Panel-Termin/ })
			.click();
		await copy.waitFor();
		const chosen = await copy.getByLabel('Programmpunkt', { exact: true }).last().inputValue();
		check('Warnung lösen: Klick auf den Termin öffnet ihn', chosen === 'Panel-Termin', chosen);
		await second.keyboard.press('Escape');
		await copy.waitFor({ state: 'detached' });
		await row
			.getByRole('group', { name: 'Panel-Termin' })
			.getByRole('button', { name: /austragen$/ })
			.click();
		await row.waitFor({ state: 'detached' });
		const done = second.locator('[data-sonner-toast]').first();
		check(
			'Warnung lösen: ausgetragen',
			(await done.innerText()).includes('ist aus „Panel-Termin“')
		);
		await done.getByRole('button', { name: 'Rückgängig' }).click();
		await row.waitFor();
		check('Warnung lösen: rückgängig', true);

		// „Öffnen“ zeigt Person und Orte im Kalender und springt zu den Punkten
		await row.getByRole('button', { name: 'Öffnen' }).click();
		await second.waitForURL(/ansicht=kalender/);
		const spot = second.locator('.calendar-item', { hasText: 'Panel-Gleichzeitig' }).first();
		await spot.waitFor();
		await second.waitForTimeout(300);
		check(
			'Warnung öffnen: Kalender, auf die Person gefiltert, Punkt im Bild',
			/filter=p\d+/.test(second.url()) &&
				(await spot.evaluate((el) => {
					const { top, bottom } = el.getBoundingClientRect();
					return top < innerHeight && bottom > 0;
				})),
			second.url()
		);

		// Rechts neben den Punkten bleibt Platz: dort legt ein Klick zur belegten Zeit etwas Neues an
		await second.goto(`${BASE}/ablauf?event=${e}&tag=${day1}&ansicht=kalender`);
		await spot.scrollIntoViewIfNeeded();
		const right = (await spot.boundingBox())!;
		await second.mouse.click(right.x + right.width + 20, right.y + right.height / 2);
		await copy.getByRole('button', { name: 'Anlegen' }).waitFor();
		const at = await copy.locator('input[type=time]').first().inputValue();
		check('Kalender: neben einem Punkt anlegen', at >= '10:30' && at < '11:30', at);
		await second.keyboard.press('Escape');
		await copy.waitFor({ state: 'detached' });

		// Aufziehen, auch von unten nach oben: Beginn und Ende stehen im Panel; Esc bricht ab
		await spot.scrollIntoViewIfNeeded();
		const beside = (await spot.boundingBox())!;
		const draw = async (cancel: boolean) => {
			const x = beside.x + beside.width + 20;
			await second.mouse.move(x, beside.y + beside.height - 3);
			await second.mouse.down();
			await second.mouse.move(x, beside.y + beside.height / 2, { steps: 3 });
			await second.mouse.move(x, beside.y + 3, { steps: 3 });
			if (cancel) await second.keyboard.press('Escape');
			await second.mouse.up();
		};
		await draw(true);
		await second.waitForTimeout(300);
		check('Kalender: Esc bricht das Aufziehen ab', (await copy.count()) === 0);
		await draw(false);
		await copy.getByRole('button', { name: 'Anlegen' }).waitFor();
		const times = await copy
			.locator('input[type=time]')
			.evaluateAll((all) => all.map((i) => (i as HTMLInputElement).value).join('–'));
		check('Kalender: aufgezogen mit Beginn und Ende', times === '10:30–11:30', times);

		// Zu wenig Plätze: „Aufteilen“ öffnet die Fahrt gleich beim Aufteilen
		const { createVehicle: tiny } = await must(
			admin,
			`mutation($e: Int!) { createVehicle(eventId: $e, name: "Panel-Roller", seats: 1) }`,
			{ e }
		);
		await item(`title: "Panel-Voll", time: "15:00", vehicleId: ${tiny}, ${ride}`, [anna, ben]);
		await second.goto(`${BASE}/ablauf?event=${e}&tag=${day1}&ansicht=liste`);
		await box.locator('summary').first().click();
		const full = box.locator('li', { hasText: 'Panel-Roller hat 1' });
		await full.getByRole('button', { name: 'Lösen' }).click();
		await full.getByRole('button', { name: 'Auf Fahrzeuge aufteilen' }).click();
		await copy.getByRole('button', { name: 'Abbrechen' }).waitFor();
		check(
			'Warnung lösen: Aufteilen ist offen, Fahrzeuge geladen',
			(await copy.innerText()).includes('Panel-Bus A')
		);
	}

	// ---- Tag wechseln: die Warnungen des vorigen verschwinden sofort ----
	await second.goto(`${BASE}/ablauf?event=${e}&tag=${day1}`);
	const warned = second.locator('main').getByLabel(/^Warnung: /);
	await warned.first().waitFor();
	const notes = second.locator('main details:not(header details)').filter({ hasText: 'Warnung' });
	const noted = await notes.count();
	await intercept(second, 'lagebild', () => new Promise(() => {}));
	await second.locator('main').getByText('Zweiter').first().click();
	await second.waitForURL(new RegExp(`tag=${day2}`));
	await second.waitForTimeout(400);
	check(
		'Tag wechseln: keine Warnungen vom vorigen Tag',
		noted > 0 && (await notes.count()) === 0,
		noted
	);
	await second.unroute('**/api/graphql**');

	// ---- Abgelaufene Anmeldung: sagt es, statt „Unauthorized“ ----
	await second.goto(`${BASE}/personen?event=${e}`);
	await second.locator('main').getByText('Panel Cem', { exact: true }).first().click();
	await copy.locator('input').first().fill('Panel Cemx');
	await second.context().clearCookies();
	await copy.getByRole('button', { name: 'Speichern' }).click();
	const toast = await second.locator('[data-sonner-toast]').first().innerText();
	check(
		'Abgelaufene Anmeldung: verständlich, und das Getippte bleibt',
		toast.includes('Deine Anmeldung ist abgelaufen') &&
			(await copy.locator('input').first().inputValue()) === 'Panel Cemx',
		toast
	);

	// ---- „Strich für“: Enter ohne Tippen behält die Wahl; ohne Netz steht da, was los ist ----
	// ---- Veranstaltung löschen: erst mit dem richtigen Namen ----
	{
		const gone = (
			await must(
				admin,
				`mutation { createEvent(project: "dmun", year: 2097, kind: "vbt", name: "Panel Weg") { id } }`
			)
		).createEvent.id as number;
		await page.goto(`${BASE}/daten?event=${e}`);
		await page.getByRole('button', { name: 'Panel Weg bearbeiten' }).click();
		await page.getByRole('button', { name: 'Veranstaltung löschen' }).click();
		const dialog = page.getByRole('alertdialog');
		const field = dialog.getByLabel('Gib zum Bestätigen');
		const go = dialog.getByRole('button', { name: 'Endgültig löschen' });
		const exists = async () =>
			(await must(admin, '{ events { id } }')).events.some((x: { id: number }) => x.id === gone);
		const locked = await go.isDisabled();
		await field.fill('Panel We');
		await field.press('Enter');
		check(
			'Veranstaltung löschen: ohne den ganzen Namen gesperrt',
			locked && (await go.isDisabled()) && (await dialog.isVisible()) && (await exists())
		);
		await page.context().grantPermissions(['clipboard-read', 'clipboard-write']);
		await dialog.getByRole('button', { name: 'Kopieren' }).click();
		await dialog.getByText('Kopiert', { exact: true }).waitFor();
		await field.fill('');
		await field.press('Control+V');
		await go.click();
		await dialog.waitFor({ state: 'detached' });
		await page.getByRole('button', { name: 'Panel Weg bearbeiten' }).waitFor({ state: 'detached' });
		check('Veranstaltung löschen: Name kopiert und eingefügt, dann weg', !(await exists()));
	}

	// ---- Leere Seiten: Agenda und Ping, dazu weiterhin, was zu tun ist ----
	await add('createPerson', 'Panel Neu', ', email: "panel.neu@example.invalid"');
	const idle = await signIn('panel.neu@example.invalid');
	await idle.goto(`${BASE}/plan?event=${e}`);
	await idle.getByRole('heading', { name: 'Für dich ist noch nichts eingetragen' }).waitFor();
	await idle.getByRole('button', { name: 'Klemmbrett schütteln' }).click();
	check(
		'Mein Plan: noch nicht eingeteilt',
		await idle.getByText('Herausgefallen: ein Bleistift').isVisible()
	);
	await idle.context().close();
	const free = await day('Leerer Tag', '2097-03-20');
	for (const view of ['', '&ansicht=kalender']) {
		await page.goto(`${BASE}/ablauf?event=${e}&tag=${free}${view}`);
		await page.getByText('Noch keine Programmpunkte. Lege oben rechts den ersten an.').waitFor();
	}
	await page.goto(`${BASE}/lage?event=${e}&tag=${free}`);
	await page.getByText('Keine Fahrten an diesem Tag.').first().waitFor();
	check('Ablaufplan und Lagebild: leerer Tag mit Hinweis', true);
	const me = await signIn('panel.anna@example.invalid');
	await me.goto(`${BASE}/meine-getraenke?event=${e}`);
	await me.getByRole('heading', { name: 'Der Kühlschrank ist noch leer' }).waitFor();
	const said = async () => (await me.locator('blockquote').allInnerTexts()).join();
	const first = await said();
	await me.getByRole('button', { name: 'Kühlschrank öffnen' }).click();
	check('Meine Getränke: ohne Sorten der leere Kühlschrank', (await said()) !== first);
	await must(
		admin,
		`mutation($e: Int!) { saveDrink(eventId: $e, name: "Panel-Saft", free: false, available: true) }`,
		{
			e
		}
	);
	await me.goto(`${BASE}/meine-getraenke?event=${e}`);
	const who = me.getByRole('combobox', { name: 'Strich für' });
	await who.click();
	await who.fill('Panel Ben');
	await who.press('Enter');
	await who.click();
	await who.press('Enter');
	const chosen = await who.inputValue();
	check('„Strich für“: noch einmal Enter behält die Person', chosen === 'Panel Ben', chosen);
	await intercept(me, 'mySchedule', (r) => r.abort());
	await me.reload();
	await me.waitForTimeout(1500);
	const offline = await me.locator('main').innerText();
	check(
		'Meine Getränke: ohne Antwort eine Meldung statt endlosem Laden',
		(await me.locator('main .loading').count()) === 0 && /fetch|Fehler|Verbindung/i.test(offline),
		offline
	);
	check('Keine Fehler auf den Seiten', errors.length === 0, errors);
} catch (x) {
	check('Ablauf abgebrochen', false, String(x).slice(0, 900));
	for (const [n, p] of browser
		.contexts()
		.flatMap((c) => c.pages())
		.entries())
		await p.screenshot({ path: `/tmp/check-panels-fehler-${n}.png` }).catch(() => {});
} finally {
	await browser.close();
	await must(admin, `mutation($id: Int!) { deleteEvent(id: $id) }`, { id: e });
}
console.log(failed() ? `\n${failed()} Prüfung(en) fehlgeschlagen` : '\nalle Prüfungen ok');
process.exit(failed() ? 1 : 0);
