// „Mein Plan“ ohne Netz (Service Worker, #lib/offline) gegen den Build: BASE_URL=… bun scripts/check-offline.ts
// Der Dev-Server hat keinen Service Worker.
import { chromium } from 'playwright-core';
import { ADMIN, BASE, check, failed, login, must, signInOn } from './devSession';

const admin = await login(ADMIN);
const { events } = await must(admin, '{ events { id year } }');
const demo = events.find((e: { year: number }) => e.year === 2089).id as number;
const { people } = await must(
	admin,
	'query($e: Int!) { people(eventId: $e) { id name email } days(eventId: $e) { id items { assignments { personId } } } }',
	{ e: demo }
);
const me = people.find((p: { name: string }) => p.name === 'Lena Lärche') as { email: string };

const browser = await chromium.launch({ executablePath: process.env.CHROMIUM_PATH });
try {
	const context = await browser.newContext({
		locale: 'de-DE',
		viewport: { width: 390, height: 900 }
	});
	const page = await context.newPage();
	page.setDefaultTimeout(12_000);
	await signInOn(page, me.email);
	const kept = () =>
		page.evaluate(async () => {
			const keys = (await caches.has('mein-plan'))
				? await (await caches.open('mein-plan')).keys()
				: [];
			return keys.map((r) => new URL(r.url).pathname);
		});
	const until = async (done: (paths: string[]) => boolean) => {
		for (let i = 0; i < 60 && !done(await kept()); i++) await page.waitForTimeout(150);
		return kept();
	};
	const banner = page.getByText(/Keine Verbindung, Stand/);
	const shuttle = page.getByText('Shuttle zum Tagungszentrum').first();
	const open = async (path: string) => {
		await page.goto(`${BASE}${path}`);
		await page.evaluate(() => navigator.serviceWorker.ready.then(() => {}));
	};

	await open('/plan');
	await shuttle.waitFor();
	const paths = await until((p) => p.includes('/plan'));
	check(
		'Offline: Plan, Seite und Dateien gespeichert',
		paths.includes('/offline/plan.json') &&
			paths.includes('/plan') &&
			paths.some((p) => p.endsWith('.woff2')),
		paths
	);
	check('Offline: mit Netz kein Hinweis', !(await banner.isVisible()));

	// Verbindung fällt weg, während die Seite offen ist
	await context.setOffline(true);
	await banner.waitFor();
	check('Offline: offene Seite bleibt lesbar', await shuttle.isVisible());

	// Neu geöffnet, auch über einen anderen Link
	await page.reload();
	await banner.waitFor();
	check('Offline: neu geladen aus dem Speicher', await shuttle.isVisible());
	check(
		'Offline: nichts lässt sich ändern',
		(await page.getByRole('button', { name: /Losgefahren|Anwesenheit|Mehr/ }).count()) === 0
	);
	check(
		'Offline: Symbole sind da',
		await page.evaluate(() => document.fonts.check('16px "Phosphor-Duotone"'))
	);
	await page.goto(`${BASE}/`);
	await page.waitForURL(/\/plan$/);
	await banner.waitFor();
	check('Offline: andere Seiten führen zu „Mein Plan“', await shuttle.isVisible());
	await page.getByRole('link', { name: 'Getränke' }).last().click();
	await page.getByText('Ohne Netz gibt es nur').waitFor();
	check('Offline: „Meine Getränke“ sagt, was los ist', true);
	await page.goto(`${BASE}/plan`);
	await banner.waitFor();

	// Wieder Netz: aktualisiert sich ohne Neuladen
	await context.setOffline(false);
	await banner.waitFor({ state: 'detached' });
	check('Offline: mit Netz von selbst wieder aktuell', await shuttle.isVisible());

	// Eine alte Fassung im Speicher darf mit Netz nie erscheinen und wird ersetzt
	const stale = () =>
		page.evaluate(async () => {
			const cache = await caches.open('mein-plan');
			await cache.put(
				'/plan',
				new Response('<h1>Alte Fassung</h1>', { headers: { 'content-type': 'text/html' } })
			);
			await cache.put('/_app/immutable/alt.js', new Response(''));
		});
	await stale();
	await open('/plan');
	await shuttle.waitFor();
	const after = await until((p) => !p.includes('/_app/immutable/alt.js'));
	check(
		'Update: neue Fassung vom Server, Reste der alten weg',
		!after.includes('/_app/immutable/alt.js'),
		after
	);
	await context.setOffline(true);
	await page.reload();
	await banner.waitFor();
	check('Update: auch der Speicher hat danach die neue', await shuttle.isVisible());
	await context.setOffline(false);

	// Server weg (Deployment), Gerät online
	await page.route('**/api/graphql**', (r) => r.fulfill({ status: 502, body: 'Bad Gateway' }));
	await page.reload();
	await banner.waitFor();
	check('Server nicht da: gespeicherter Plan statt Fehler', await shuttle.isVisible());
	await page.unroute('**/api/graphql**');

	// Anderes Konto am selben Gerät ohne Abmelden, danach Abmelden
	await context.clearCookies();
	await signInOn(page, 'admin@dev.test');
	await open('/plan');
	await page.getByRole('heading', { name: 'Mein Plan' }).waitFor();
	await until((p) => !p.includes('/offline/plan.json'));
	const left = await page.evaluate(async () => {
		const hit = await caches.match('/offline/plan.json', { cacheName: 'mein-plan' });
		return hit ? ((await hit.json()) as { email: string }).email : null;
	});
	check(
		'Anderes Konto: vom vorigen bleibt nichts',
		left !== me.email && !(await shuttle.isVisible())
	);

	await context.clearCookies();
	await signInOn(page, me.email);
	await open('/plan');
	await shuttle.waitFor();
	await until((p) => p.includes('/plan'));
	await page.goto(`${BASE}/logout`);
	await page.goto(`${BASE}/login`).catch(() => {});
	await page.goto(`${BASE}/hilfe`);
	check('Abmelden löscht den gespeicherten Plan', (await kept()).length === 0, await kept());
} catch (e) {
	check('Ablauf abgebrochen', false, String(e));
} finally {
	await browser.close();
}
if (failed()) process.exit(1);
