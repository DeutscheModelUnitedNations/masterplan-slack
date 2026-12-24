// Bilder fürs Handbuch (static/handbuch/<design>/<id>.jpg) aus der Demo-Veranstaltung, hell und dunkel.
// Läuft gegen die Prüf-Umgebung, nie gegen den Dev-Server mit .env (echte Slack-Konten im Bild):
//   bun run check:all --keep           (zweites Terminal, wartet auf Strg+C)
//   bun run docs:screenshots [id …]  (ohne ids: alle Bilder)
import { mkdir } from 'node:fs/promises';
import { chromium, type Page } from 'playwright-core';
import { DEMO_PEOPLE, DEMO_YEAR } from './demoData';
import { ADMIN, BASE, login, must, request, type Session } from './devSession';
import { SHOT_THEMES } from '../src/lib/handbuch';
import type { View } from '../src/lib/types';

if (!BASE.endsWith(':8889'))
	throw new Error(`Nur gegen die Prüf-Umgebung (bun run check:all --keep, :8889), nicht ${BASE}`);

type Shot = {
	id: string;
	view: View;
	/** Wer schaut: Global Admin oder eine Demo-Person ohne Rolle */
	as?: 'admin' | 'person';
	/** weitere URL-Parameter, z. B. tag=… */
	query?: string;
	/** Klicks nach dem Laden */
	steps?: (page: Page) => Promise<unknown>;
	/** nur dieses Element statt der ganzen Seite */
	clip?: string;
	height?: number;
	/** Handy statt Bildschirm: 390 */
	width?: number;
};

const main = (page: Page) => page.locator('main');
const click =
	(name: string | RegExp, exact = true) =>
	(page: Page) =>
		main(page).getByRole('button', { name, exact }).first().click();
const openFirstRow = (page: Page) =>
	main(page).locator('li button:visible:not(header *), tbody tr:visible').first().click();
const MODAL = '.modal-open .modal-box';
const openShuttle = (page: Page) =>
	main(page).getByText('Shuttle zum Tagungszentrum').first().click();
const tab = (name: string) => (page: Page) =>
	page.getByRole('button', { name, exact: true }).first().click();

// Jede Seite des Handbuchs zeigt mindestens eins; check-handbuch prüft, dass es alle Bilder gibt.
const SHOTS: Shot[] = [
	{ id: 'mein-plan', view: 'plan', as: 'person', height: 1100 },
	{ id: 'handy', view: 'plan', as: 'person', width: 390, height: 800 },
	{ id: 'ablaufplan', view: 'ablauf', height: 1000 },
	{
		id: 'rundgang',
		view: 'ablauf',
		steps: async (page) => {
			await page.locator('header').getByRole('button', { name: "So funktioniert's" }).click();
			await page.getByRole('button', { name: 'Rundgang starten' }).click();
			await page.locator('.driver-popover').waitFor();
			await page.waitForTimeout(500);
		}
	},
	{
		id: 'warnung-loesen',
		view: 'ablauf',
		steps: async (page) => {
			await main(page).getByText('Sitzungstag').first().click();
			const box = main(page).locator('[data-tour=warnungen]');
			await box.locator('summary').first().click();
			await box
				.locator('li', { hasText: 'Presseinterview' })
				.filter({ hasText: 'an verschiedenen Orten' })
				.getByRole('button', { name: 'Lösen' })
				.click();
		},
		height: 1000
	},
	{ id: 'ablaufplan-kalender', view: 'ablauf', steps: tab('Kalender'), height: 1000 },
	{
		id: 'kalender-nebeneinander',
		view: 'ablauf',
		steps: async (page) => {
			await tab('Kalender')(page);
			await tab('Nebeneinander')(page);
			for (const [n, name] of ['Logistik', 'Presse'].entries()) {
				const column = main(page).locator('section').nth(n);
				await column.getByRole('combobox').fill(name);
				await page.keyboard.press('Enter');
				await column.getByRole('button', { name: `${name} entfernen` }).waitFor();
			}
			await page.keyboard.press('Escape');
		},
		height: 1100
	},
	{
		id: 'programmpunkt',
		view: 'ablauf',
		steps: openShuttle,
		height: 1200
	},
	{
		id: 'suche',
		view: 'ablauf',
		steps: async (page) => {
			await page.keyboard.press('Control+k');
			await page.getByRole('dialog', { name: 'Suche' }).getByRole('combobox').fill('see');
			await page
				.getByRole('option', { name: /Plenum/ })
				.first()
				.waitFor();
		}
	},
	{
		id: 'duplizieren',
		view: 'ablauf',
		steps: async (page) => {
			await page.locator('main').getByText('Spülen').first().click();
			await page.locator('.side-panel').getByRole('button', { name: 'Duplizieren' }).click();
			await page.locator('.side-panel fieldset input').last().check();
		},
		height: 1000
	},
	{
		id: 'aufgabe',
		view: 'ablauf',
		height: 1300,
		steps: async (p) => {
			await p.locator('main').getByText('Spülen').first().click();
			await p.locator('.side-panel').getByLabel('Benötigte Personen').fill('6');
			await p
				.locator('.side-panel')
				.getByRole('button', { name: /Person(en)? vorschlagen/ })
				.click();
			await p.locator('.side-panel').getByRole('button', { name: 'Einteilen' }).waitFor();
		}
	},
	{
		id: 'verantwortlich',
		view: 'ablauf',
		steps: (page) =>
			main(page)
				.getByRole('button', { name: /Plenum/ })
				.first()
				.click(),
		clip: '.side-panel',
		height: 1100
	},
	{
		// Nur die Vorschau: aufgeteilt wird erst mit „In … Fahrten aufteilen“
		id: 'fahrt-aufteilen',
		view: 'ablauf',
		steps: async (page) => {
			await openShuttle(page);
			await page
				.locator('.side-panel')
				.getByRole('button', { name: 'Auf Fahrzeuge aufteilen' })
				.click();
			for (const v of ['Bus 1', 'Bus 2']) {
				const box = page.locator('.side-panel label', { hasText: v }).getByRole('checkbox');
				if (!(await box.isChecked())) await box.check();
			}
		},
		clip: '.side-panel',
		height: 900
	},
	{ id: 'lagebild', view: 'lage', height: 1100 },
	{ id: 'lagebild-fahrplan', view: 'lage', steps: tab('Fahrplan') },
	{ id: 'lagebild-startorte', view: 'lage', steps: tab('Startorte') },
	{ id: 'fahrzeuge', view: 'lage', steps: tab('Fahrzeuge') },
	{
		id: 'lagebild-belegung',
		view: 'lage',
		steps: async (page) => {
			await tab('Personen je Ort')(page);
			const cells = main(page).locator('td button');
			await cells.first().click();
			await cells.nth(3).click();
			await main(page).getByText('in allen gewählten Feldern').waitFor();
		}
	},
	{
		id: 'lagebild-wege',
		view: 'lage',
		steps: async (page) => {
			await tab('Wege')(page);
			await tab('Bänder')(page);
			await main(page).locator('button[aria-expanded]:not(header *)').first().click();
		}
	},
	{ id: 'personen', view: 'personen' },
	{ id: 'person', view: 'personen', steps: openFirstRow, height: 1100 },
	{ id: 'anwesenheit', view: 'personen', steps: tab('Anwesenheit') },
	{ id: 'aufgaben', view: 'personen', steps: tab('Aufgaben') },
	{
		id: 'slack-import',
		view: 'personen',
		steps: async (page) => {
			await click('Aus Slack')(page);
			await page.getByRole('button', { name: /orga-team/ }).click();
			await page.getByRole('heading', { name: /^Neu/ }).waitFor();
		},
		height: 1100
	},
	{ id: 'gruppen', view: 'gruppen' },
	{ id: 'orte', view: 'orte', steps: openFirstRow },
	{ id: 'getraenke', view: 'getraenke' },
	{
		id: 'getraenke-striche',
		view: 'meine-getraenke',
		as: 'person',
		steps: async (page) => {
			const who = page.getByRole('combobox', { name: 'Strich für' });
			await who.fill('Lena');
			await who.press('Enter');
			await page.getByRole('button', { name: 'Strich machen für Lena Lärche: Cola' }).waitFor();
		}
	},
	{ id: 'slack-versand', view: 'versand' },
	{
		id: 'slack-checkliste',
		view: 'versand',
		steps: async (page) => {
			await main(page).getByText('Sitzungstag').first().click();
			await main(page)
				.getByText(/wichtige Warnungen/)
				.waitFor();
		}
	},
	{
		id: 'slack-nachrichten',
		view: 'versand',
		steps: click('Nachrichten erstellen'),
		height: 1100
	},
	{
		// Abbrechen statt Jetzt senden; die Prüf-Umgebung schickt ohnehin nur an den Fake-Slack
		id: 'slack-bestaetigung',
		view: 'versand',
		steps: async (page) => {
			await click('Nachrichten erstellen')(page);
			await page.getByRole('button', { name: 'Direktnachrichten', exact: true }).click();
			await page.getByRole('button', { name: /Nachrichten senden…/ }).click();
			await page.locator(MODAL).waitFor();
		},
		clip: MODAL
	},
	{ id: 'veranstaltungen', view: 'daten', height: 1000 },
	{
		id: 'veranstaltung-loeschen',
		view: 'daten',
		steps: async (page) => {
			await page.getByRole('button', { name: 'DMUN 2089 bearbeiten' }).click();
			await page.getByRole('button', { name: 'Veranstaltung löschen' }).click();
			await page.getByRole('alertdialog').waitFor();
		}
	},
	{
		// Der eigene Export als Datei, bis zur Vorschau; importiert wird nichts
		id: 'import-vorschau',
		view: 'daten',
		steps: async (page) => {
			const xlsx = await request(sessions.admin, `${BASE}/api/export?eventId=${event}`);
			await click('Import starten')(page);
			await page.locator(`${MODAL} input[type=file]`).setInputFiles({
				name: 'masterplan.xlsx',
				mimeType: 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet',
				buffer: Buffer.from(await xlsx.arrayBuffer())
			});
			await page.locator(MODAL).getByRole('button', { name: 'Einlesen' }).click();
			await page.locator(`${MODAL} .divider`).waitFor();
		},
		clip: MODAL,
		height: 1400
	},
	{ id: 'rollen', view: 'rollen' },
	{
		id: 'rolle-zuweisen',
		view: 'rollen',
		steps: async (page) => {
			await click('Rolle zuweisen', false)(page);
			const panel = page.locator('.side-panel');
			await panel.getByRole('combobox').nth(0).selectOption({ label: 'Lesen' });
			await panel
				.getByRole('combobox')
				.nth(1)
				.selectOption({ label: `DMUN ${DEMO_YEAR}` });
			await panel.getByRole('button', { name: /Logistik/ }).click();
		},
		clip: '.side-panel',
		height: 1100
	},
	{ id: 'ki-zugang', view: 'ki-zugang' }
];

// Animationen würden halb fotografiert
const FREEZE = `*,*::before,*::after{animation:none!important;transition:none!important;caret-color:transparent!important}`;

async function demoEvent(admin: Session) {
	const { events } = await must(admin, `{ events { id project year kind } }`);
	const demo = events.find(
		(e: { project: string; year: number; kind: string }) =>
			e.project === 'dmun' && e.year === DEMO_YEAR && e.kind === 'konferenz'
	);
	if (!demo) throw new Error(`Keine Demo-Konferenz DMUN ${DEMO_YEAR}: erst bun run db:seed:demo`);
	return demo.id as number;
}

// Ohne Angabe alle, sonst nur diese Bilder
const only = process.argv.slice(2);
const shots = SHOTS.filter((s) => !only.length || only.includes(s.id));
const sessions = { admin: await login(ADMIN), person: await login(DEMO_PEOPLE[0].email) };
const event = await demoEvent(sessions.admin);
const { hostname } = new URL(BASE);
// --lang: sonst zeigen Uhrzeitfelder „08:45 AM“
const browser = await chromium.launch({
	executablePath: process.env.CHROMIUM_PATH,
	args: ['--lang=de-DE'],
	// Datei- und Datumsfelder folgen der Sprache des Prozesses, nicht --lang
	env: { ...process.env, LANG: 'de_DE.UTF-8', LANGUAGE: 'de' }
});
const failures: string[] = [];
try {
	// Hell und dunkel nebeneinander
	await Promise.all(
		SHOT_THEMES.map(async (theme) => {
			await mkdir(`static/handbuch/${theme}`, { recursive: true });
			for (const shot of shots) {
				const context = await browser.newContext({
					locale: 'de-DE',
					timezoneId: 'Europe/Berlin',
					viewport: { width: shot.width ?? 1440, height: shot.height ?? 900 },
					colorScheme: theme,
					reducedMotion: 'reduce'
				});
				await context.addCookies(
					[...sessions[shot.as ?? 'admin'].cookies].map(([name, value]) => ({
						name,
						value,
						domain: hostname,
						path: '/'
					}))
				);
				await context.addInitScript((t) => {
					localStorage.setItem('theme', t);
					// ohne das Angebot „Rundgang starten“
					localStorage.setItem('rundgang', '["alle"]');
				}, theme);
				const page = await context.newPage();
				page.setDefaultTimeout(15_000);
				try {
					const query = new URLSearchParams(shot.query);
					if (shot.as !== 'person') query.set('event', String(event));
					await page.goto(`${BASE}/${shot.view}?${query}`);
					await page.addStyleTag({ content: FREEZE });
					await main(page).locator('h1').waitFor();
					await page.waitForLoadState('networkidle');
					await shot.steps?.(page);
					await page.waitForTimeout(800);
					await page.evaluate(() => document.fonts.ready);
					const path = `static/handbuch/${theme}/${shot.id}.jpg`;
					const options = { path, type: 'jpeg', quality: 80 } as const;
					if (shot.clip) await page.locator(shot.clip).first().screenshot(options);
					else await page.screenshot(options);
					console.log(`ok   ${theme}/${shot.id}`);
				} catch (e) {
					failures.push(`${theme}/${shot.id}: ${(e as Error).message.split('\n')[0]}`);
					console.log(`FAIL ${theme}/${shot.id}`);
				} finally {
					await context.close();
				}
			}
		})
	);
} finally {
	await browser.close();
}
if (failures.length) {
	console.log(failures.join('\n'));
	process.exit(1);
}
