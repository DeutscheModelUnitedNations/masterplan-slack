// Browser-Test der Shuttle-Abläufe gegen den laufenden Dev-Server (bun run dev:oidc):
// Fahrt aufteilen, aufgeteilte Fahrt löschen, Leerfahrt anlegen, Mietzeitraum.
// Legt eine eigene Veranstaltung DMUN 2091 mit Testnamen an und löscht sie danach wieder.
// Browser: der von Playwright (bunx playwright-core install chromium-headless-shell) oder CHROMIUM_PATH.
import { chromium, type Request } from 'playwright-core';
import { ADMIN, BASE, login, must, signInOn } from './devSession';

const browser = await chromium.launch({ executablePath: process.env.CHROMIUM_PATH });
const page = await browser.newPage({ viewport: { width: 1440, height: 1100 }, locale: 'de-DE' });
page.on('pageerror', (e) => console.log('Seitenfehler:', e.message.split('\n')[0]));
const panel = page.locator('.side-panel');
const main = page.locator('main');

// Warten, bis die App 300 ms lang nichts mehr lädt, höchstens `ms` plus 3 s. Der Live-Kanal bleibt immer offen.
const loading = new Set<Request>();
let lastActivity = Date.now();
page.on('request', (r) => {
	if (r.resourceType() !== 'eventsource') loading.add(r);
	lastActivity = Date.now();
});
const loaded = (r: Request) => {
	loading.delete(r);
	lastActivity = Date.now();
};
page.on('requestfinished', loaded);
page.on('requestfailed', loaded);
async function wait(ms = 900) {
	const start = (lastActivity = Date.now());
	do await page.waitForTimeout(50);
	while ((loading.size || Date.now() - lastActivity < 300) && Date.now() - start < ms + 3000);
}

let failures = 0;
function check(name: string, ok: boolean, detail?: unknown) {
	if (!ok) failures++;
	console.log(
		ok ? 'ok  ' : 'FEHLER',
		name,
		ok || detail === undefined ? '' : String(detail).slice(0, 600)
	);
}

// Rückfragen der App (dialog.modal) beantworten: true = letzter Knopf, false = erster, Zahl = dieser Knopf
let answer: boolean | number = true;
const questions: string[] = [];
await page.exposeFunction('__answer', () => answer);
await page.exposeFunction('__asked', (t: string) => questions.push(t));
const autoAnswer = () => {
	const w = window as unknown as {
		__answer: () => Promise<boolean | number>;
		__asked: (t: string) => void;
	};
	new MutationObserver(() => {
		const d = document.querySelector<HTMLDialogElement & { done?: boolean }>('dialog.modal[open]');
		if (!d || d.done) return;
		d.done = true;
		w.__asked(d.querySelector('h2')?.textContent ?? '');
		w.__answer().then((a) => {
			const buttons = d.querySelectorAll<HTMLButtonElement>('.modal-action button');
			(typeof a === 'number' ? buttons[a] : buttons[a ? buttons.length - 1 : 0]).click();
		});
	}).observe(document, { subtree: true, childList: true, attributes: true });
};
await page.addInitScript(autoAnswer);

// Anmelden über den Mock-OIDC
await signInOn(page, 'admin@dev.test');
await wait(2000);

const go = async (view: string, query: string) => {
	await page.goto(`${BASE}/${view}?${query}`);
	await wait(2200);
};
const create = async (button: string, name: string) => {
	await main.getByRole('button', { name: button, exact: true }).click();
	await panel.locator('input').first().fill(name);
	await panel.getByRole('button', { name: 'Anlegen' }).click();
	await wait(700);
};

await go('daten', 'event=1');
await main.getByRole('button', { name: 'Veranstaltung', exact: true }).click();
await panel.locator('select').first().selectOption('dmun');
await panel.locator('input[type=number]').fill('2091');
await panel.getByRole('button', { name: 'Anlegen' }).click();
await wait(2000);
const ev = new URL(page.url()).searchParams.get('event');
const fixture = ev && (await main.innerText()).includes('2091');
if (!fixture) throw new Error('Test-Veranstaltung 2091 wurde nicht angelegt');

try {
	await go('personen', `event=${ev}`);
	for (const n of ['Test Anna', 'Test Ben', 'Test Cem', 'Test Dana']) await create('Person', n);
	await go('orte', `event=${ev}`);
	for (const n of ['Testhotel', 'Testhalle']) await create('Ort', n);

	const days: Record<string, string> = {};
	await go('ablauf', `event=${ev}`);
	for (const [label, date] of [
		['Aufteilen', '2091-03-13'],
		['Leerfahrt', '2091-03-14'],
		['Miete', '2091-03-15']
	]) {
		await main
			.getByRole('button', { name: /^(Tag anlegen|Tag)$/ })
			.first()
			.click();
		await panel.locator('input').first().fill(label);
		await panel.locator('input[type=date]').fill(date);
		await panel.getByRole('button', { name: 'Tag anlegen' }).click();
		await wait(1200);
		days[label] = new URL(page.url()).searchParams.get('tag')!;
	}

	// Shuttle Testhotel → Testhalle im Dialog vorbereiten (noch nicht speichern)
	const trip = async (title: string, time: string, end?: string) => {
		await main.getByRole('button', { name: 'Programmpunkt', exact: true }).click();
		await panel.getByRole('button', { name: 'Shuttle' }).click();
		await panel.getByLabel('Titel', { exact: true }).last().fill(title);
		await panel.locator('input[type=time]').first().fill(time);
		if (end) await panel.locator('input[type=time]').nth(1).fill(end);
		for (const [l, v] of [
			['Start', 'hotel'],
			['Ziel', 'halle']
		]) {
			await panel.getByRole('combobox', { name: l }).fill(v);
			await page.keyboard.press('Enter');
		}
		await panel.getByRole('button', { name: 'Alle', exact: true }).click();
	};
	const newVehicle = async (name: string, seats?: number) => {
		await panel.locator('#item-vehicle').selectOption({ label: '+ Neues Fahrzeug …' });
		await wait(300);
		await panel.getByLabel('Name des neuen Fahrzeugs').fill(name);
		if (seats) await panel.getByLabel('Sitzplätze des neuen Fahrzeugs').fill(String(seats));
		await panel.getByRole('button', { name: 'Fahrzeug anlegen' }).click();
		await wait(800);
	};
	const save = async () => {
		await panel.getByRole('button', { name: 'Anlegen', exact: true }).click();
		await wait(1500);
	};
	const split = async (title: string, vans: string[]) => {
		await trip(title, '08:00');
		await panel.getByRole('button', { name: 'Anlegen und aufteilen' }).click();
		await wait(1500);
		for (const n of vans) await panel.getByRole('checkbox', { name: new RegExp(n) }).check();
		await wait(500);
		await panel
			.getByRole('button', { name: new RegExp(`In ${vans.length} Fahrten aufteilen`) })
			.click();
		await wait(1800);
	};
	const remove = async (title: string, a: boolean | number) => {
		answer = a;
		await main.getByText(title).filter({ visible: true }).first().click();
		await wait(900);
		await panel.getByRole('button', { name: 'Löschen' }).click();
		await wait(1800);
	};

	// Fahrt aufteilen und aufgeteilte Fahrt löschen
	await go('ablauf', `event=${ev}&tag=${days.Aufteilen}`);
	await trip('Hin', '08:00');
	for (const n of ['Van A', 'Van B', 'Van C']) await newVehicle(n, 2);
	await panel.getByRole('button', { name: 'Anlegen und aufteilen' }).click();
	await wait(1500);
	check(
		'Aufteilen öffnet sich nach dem Anlegen',
		(await panel.innerText()).includes('mit 4 Personen'),
		await panel.innerText()
	);
	for (const n of ['Van A', 'Van B', 'Van C'])
		await panel.getByRole('checkbox', { name: new RegExp(n) }).check();
	await wait(500);
	await panel.getByRole('button', { name: /In 3 Fahrten aufteilen/ }).click();
	await wait(1800);
	let text = await main.innerText();
	check(
		'in drei Teilfahrten aufgeteilt',
		['Hin (1/3)', 'Hin (2/3)', 'Hin (3/3)'].every((t) => text.includes(t)),
		text
	);
	await remove('Hin (2/3)', 1);
	text = await main.innerText();
	check(
		'„Nur diese“ löscht eine und nummeriert neu',
		text.includes('Hin (1/2)') && text.includes('Hin (2/2)') && !text.includes('/3)'),
		text
	);
	check('Rückfrage beim Löschen', questions.at(-1) === 'Aufgeteilte Fahrt löschen', questions);
	await remove('Hin (1/2)', false);
	check('Abbrechen löscht nichts', (await main.innerText()).includes('Hin (1/2)'));
	await split('Rück', ['Van A', 'Van B']);
	check('zweite Fahrt aufgeteilt', (await main.innerText()).includes('Rück (2/2)'));
	await remove('Rück (1/2)', true);
	check('„Alle löschen“ löscht alle Teilfahrten', !(await main.innerText()).includes('Rück'));

	// Leerfahrt: Van L steht nach der ersten Fahrt in der Testhalle, die zweite startet im Testhotel
	await go('ablauf', `event=${ev}&tag=${days.Leerfahrt}`);
	for (const [title, time, end] of [
		['Hin 1', '08:00', '08:20'],
		['Hin 2', '10:00', '10:20']
	]) {
		await trip(title, time, end);
		if (title === 'Hin 1') await newVehicle('Van L');
		else {
			const option = panel.locator('#item-vehicle option').filter({ hasText: /^Van L,/ });
			await panel.locator('#item-vehicle').selectOption((await option.getAttribute('value'))!);
		}
		await panel.getByRole('button', { name: 'Test Anna fährt' }).click();
		await save();
	}
	// Nicht die Kurzhilfe im Seitenkopf, die erwähnt Warnungen auch.
	const warnings = main.locator('details:not(header details)').filter({ hasText: 'Warnung' });
	await warnings.locator('summary').first().click();
	await wait(300);
	check(
		'Warnung „Leerfahrt fehlt“',
		(await warnings.innerText()).includes('Leerfahrt fehlt: Van L steht laut Plan in Testhalle'),
		await warnings.innerText()
	);
	const away = warnings.locator('li', { hasText: 'Leerfahrt fehlt: Van L' });
	await away.getByRole('button', { name: 'Lösen' }).click();
	await away.getByRole('button', { name: 'Leerfahrt anlegen' }).click();
	await wait(1500);
	check(
		'Leerfahrt-Dialog vorausgefüllt, noch nicht angelegt',
		(await panel.getByLabel('Titel', { exact: true }).last().inputValue()) === 'Leerfahrt' &&
			(await panel.locator('input[type=time]').first().inputValue()) === '09:30' &&
			!(await main.innerText()).includes('09:30'),
		await panel.innerText()
	);
	await save();
	text = await main.innerText();
	check(
		'Leerfahrt angelegt, Warnung weg',
		/09:30[\s\S]*Leerfahrt/.test(text) && !text.includes('Leerfahrt fehlt'),
		text
	);

	// Mietzeitraum: Mietbus erst ab 10 Uhr, Fahrt um 8 Uhr
	await go('ablauf', `event=${ev}&tag=${days.Miete}`);
	await trip('Früh', '08:00', '08:20');
	await newVehicle('Mietbus');
	await save();
	await go('lage', `event=${ev}&tag=${days.Miete}`);
	await page.getByRole('button', { name: 'Fahrzeuge', exact: true }).first().click();
	await wait(1200);
	await main.getByRole('button', { name: 'Fahrzeuge bearbeiten' }).click();
	await wait(400);
	await main.getByLabel('Verfügbar ab von Mietbus').fill('2091-03-15T10:00');
	await main.getByLabel('Verfügbar ab von Mietbus').blur();
	await wait(1200);
	await main.getByRole('button', { name: 'Fertig' }).click();
	await wait(1200);
	text = await main.innerText();
	check('Mietzeitraum unter dem Namen', text.includes('ab Do 15.03. 10:00'), text);
	check(
		'Fahrt außerhalb rot markiert',
		(await main.locator('li.text-error').innerText()).includes('außerhalb des Mietzeitraums')
	);
	await go('ablauf', `event=${ev}&tag=${days.Miete}`);
	await main.getByText('Früh', { exact: true }).first().click();
	await wait(1000);
	check(
		'Hinweis im Dialog',
		(await panel.innerText()).includes('Mietbus ist erst ab Do 15.03. 10:00 verfügbar'),
		await panel.innerText()
	);
} catch (e) {
	failures++;
	console.log('FEHLER Ablauf abgebrochen:', String(e).slice(0, 700));
} finally {
	answer = true;
	await go('daten', `event=${ev}`);
	await main
		.locator('[data-project=dmun] li')
		.filter({ hasText: 'ausgewählt' })
		.getByRole('button', { name: /bearbeiten/ })
		.click();
	await panel.getByRole('button', { name: 'Löschen' }).click();
	const dialog = page.getByRole('alertdialog');
	await dialog.getByRole('textbox').fill(await dialog.locator('strong').first().innerText());
	await dialog.getByRole('button', { name: 'Endgültig löschen' }).click();
	await dialog.waitFor({ state: 'detached' });
	await wait(1800);
	const { events } = await must(await login(ADMIN), '{ events { id } }');
	if (events.some((e: { id: number }) => e.id === Number(ev))) {
		failures++;
		console.log('FEHLER Test-Veranstaltung ist noch da');
	}
	await browser.close();
}

console.log(failures ? `${failures} Prüfungen fehlgeschlagen` : 'alle UI-Prüfungen ok');
process.exit(failures ? 1 : 0);
