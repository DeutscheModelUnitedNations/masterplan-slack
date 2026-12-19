// Bilder fürs Handbuch (static/handbuch/<design>/<id>.jpg) aus der Demo-Veranstaltung, hell und dunkel.
// Läuft gegen die Prüf-Umgebung, nie gegen den Dev-Server mit .env (echte Slack-Konten im Bild):
//   bun run check:all --keep           (zweites Terminal, wartet auf Strg+C)
//   bun run docs:screenshots [filter]  (nur ids, die mit filter beginnen)
import { mkdir } from 'node:fs/promises';
import { chromium, type Page } from 'playwright-core';
import { DEMO_PEOPLE, DEMO_YEAR } from './demoData';
import { ADMIN, BASE, login, must, type Session } from './devSession';
import { SHOT_THEMES } from '../src/lib/handbuch';
import type { View } from '../src/lib/types';

if (!BASE.endsWith(':8889'))
	throw new Error(`Nur gegen die Prüf-Umgebung (bun run check:all --keep, :8889), nicht ${BASE}`);

type Shot = {
	id: string;
	view: View;
	/** Wer schaut: Global Admin oder eine Demo-Person ohne Rolle */
	as?: 'admin' | 'person';
	/** weitere URL-Parameter, z.B. tag=… */
	query?: string;
	/** Klicks nach dem Laden */
	steps?: (page: Page) => Promise<unknown>;
	/** nur dieses Element statt der ganzen Seite */
	clip?: string;
	height?: number;
};

const main = (page: Page) => page.locator('main');
const click =
	(name: string | RegExp, exact = true) =>
	(page: Page) =>
		main(page).getByRole('button', { name, exact }).first().click();
const openFirstRow = (page: Page) => main(page).locator('li button, tbody tr').first().click();
const tab = (name: string) => (page: Page) =>
	page.getByRole('button', { name, exact: true }).first().click();

// Jede Seite des Handbuchs zeigt mindestens eins; check-handbuch prüft, dass es alle Bilder gibt.
const SHOTS: Shot[] = [
	{ id: 'mein-plan', view: 'plan', as: 'person', height: 1100 },
	{ id: 'ablaufplan', view: 'ablauf', height: 1000 },
	{ id: 'ablaufplan-kalender', view: 'ablauf', steps: tab('Kalender'), height: 1000 },
	{
		id: 'programmpunkt',
		view: 'ablauf',
		steps: (page) => main(page).getByText('Shuttle zum Tagungszentrum').first().click(),
		height: 1200
	},
	{ id: 'lagebild', view: 'lage', height: 1100 },
	{ id: 'lagebild-fahrplan', view: 'lage', steps: tab('Fahrplan') },
	{ id: 'lagebild-startorte', view: 'lage', steps: tab('Startorte') },
	{ id: 'fahrzeuge', view: 'lage', steps: tab('Fahrzeuge') },
	{ id: 'personen', view: 'personen' },
	{ id: 'person', view: 'personen', steps: openFirstRow, height: 1100 },
	{ id: 'anwesenheit', view: 'personen', steps: tab('Anwesenheit') },
	{ id: 'gruppen', view: 'gruppen' },
	{ id: 'orte', view: 'orte', steps: openFirstRow },
	{ id: 'slack-versand', view: 'versand' },
	{
		id: 'slack-nachrichten',
		view: 'versand',
		steps: click('Nachrichten erstellen'),
		height: 1100
	},
	{ id: 'veranstaltungen', view: 'daten', height: 1000 },
	{ id: 'rollen', view: 'rollen' },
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

const filter = process.argv[2] ?? '';
const shots = SHOTS.filter((s) => s.id.startsWith(filter));
const sessions = { admin: await login(ADMIN), person: await login(DEMO_PEOPLE[0].email) };
const event = await demoEvent(sessions.admin);
const { hostname } = new URL(BASE);
// --lang: sonst zeigen Uhrzeitfelder „08:45 AM“
const browser = await chromium.launch({
	executablePath: process.env.CHROMIUM_PATH,
	args: ['--lang=de-DE']
});
const failures: string[] = [];
try {
	for (const theme of SHOT_THEMES) {
		await mkdir(`static/handbuch/${theme}`, { recursive: true });
		for (const shot of shots) {
			const context = await browser.newContext({
				locale: 'de-DE',
				timezoneId: 'Europe/Berlin',
				viewport: { width: 1440, height: shot.height ?? 900 },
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
			await context.addInitScript((t) => localStorage.setItem('theme', t), theme);
			const page = await context.newPage();
			page.setDefaultTimeout(15_000);
			try {
				const query = new URLSearchParams(shot.query);
				if (shot.view !== 'plan') query.set('event', String(event));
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
	}
} finally {
	await browser.close();
}
if (failures.length) {
	console.log(failures.join('\n'));
	process.exit(1);
}
