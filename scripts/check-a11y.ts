// Barrierefreiheit: jede Ansicht der Demo-Veranstaltung mit axe-core prüfen (WCAG 2.1 A/AA), hell und
// dunkel, mit aufgeklappter Kurzhilfe. Schlägt bei ernsten und kritischen Verstößen fehl. Dazu bei
// 390 px (Handy): die Seite selbst darf nicht seitlich scrollen.
// Braucht die Demo-Daten (bun run db:seed:demo) und einen laufenden Server.
import { readFileSync } from 'node:fs';
import { createRequire } from 'node:module';
import { chromium } from 'playwright-core';
import type { AxeResults } from 'axe-core';
import { DEMO_YEAR } from './demoData';
import { ADMIN, BASE, check, failed, login, must } from './devSession';
import { VIEW_IDS } from '../src/lib/types';

const axeSource = readFileSync(
	createRequire(import.meta.url).resolve('axe-core/axe.min.js'),
	'utf8'
);
const admin = await login(ADMIN);
const { events } = await must(admin, `{ events { id project year } }`);
const demo = events.find(
	(e: { project: string; year: number }) => e.project === 'dmun' && e.year === DEMO_YEAR
)?.id;
if (!demo) throw new Error(`Keine Demo-Veranstaltung DMUN ${DEMO_YEAR}: erst bun run db:seed:demo`);

// Alle Ansichten, dazu die Tabs darin
const VIEWS = [
	...VIEW_IDS,
	'ablauf?ansicht=kalender',
	'ablauf?ansicht=kalender&rechts=',
	...['fahrplan', 'belegung', 'wege', 'startorte', 'fahrzeuge'].map((v) => `lage?ansicht=${v}`),
	'personen?ansicht=anwesenheit'
];
const browser = await chromium.launch({ executablePath: process.env.CHROMIUM_PATH });
const { hostname } = new URL(BASE);
try {
	const inTheme = async (theme: string) => {
		const context = await browser.newContext({ locale: 'de-DE' });
		await context.addCookies(
			[...admin.cookies].map(([name, value]) => ({ name, value, domain: hostname, path: '/' }))
		);
		await context.addInitScript((t) => localStorage.setItem('theme', t), theme);
		const page = await context.newPage();
		page.setDefaultTimeout(15_000);
		for (const view of VIEWS) {
			await page.goto(`${BASE}/${view}${view.includes('?') ? '&' : '?'}event=${demo}`);
			await page.locator('main h1').waitFor();
			await page.waitForLoadState('networkidle');
			const help = page.locator('header').getByRole('button', { name: "So funktioniert's" });
			if (await help.count()) await help.click();
			await page.addScriptTag({ content: axeSource });
			const result: AxeResults = await page.evaluate(() =>
				// @ts-expect-error axe kommt per Script-Tag
				window.axe.run(document, { runOnly: ['wcag2a', 'wcag2aa', 'wcag21a', 'wcag21aa'] })
			);
			const bad = result.violations.filter(
				(v) => v.impact === 'serious' || v.impact === 'critical'
			);
			check(
				`${view} (${theme}): keine ernsten Verstöße`,
				bad.length === 0,
				bad.map((v) => `${v.id}: ${v.nodes.length}× z. B. ${v.nodes[0].target.join(' ')}`)
			);
			if (theme !== 'light') continue;
			await page.setViewportSize({ width: 390, height: 800 });
			await page.waitForTimeout(150);
			const wide = await page.evaluate(() => {
				const width = document.documentElement.clientWidth;
				if (document.documentElement.scrollWidth <= width) return [];
				return [...document.querySelectorAll('main *')]
					.filter((e) => e.getBoundingClientRect().right > width + 1)
					.slice(0, 3)
					.map((e) => `${e.tagName}.${e.className}`.slice(0, 120));
			});
			const fits = await page.evaluate(
				() => document.documentElement.scrollWidth <= document.documentElement.clientWidth
			);
			check(`${view} (Handy): scrollt nicht seitlich`, fits, wide);
			await page.setViewportSize({ width: 1280, height: 720 });
		}
		await context.close();
	};
	// Hell und dunkel nebeneinander
	await Promise.all(['light', 'dark'].map(inTheme));
} finally {
	await browser.close();
}
if (failed()) process.exit(1);
