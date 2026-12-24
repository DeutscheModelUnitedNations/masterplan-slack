// Speicher für „Mein Plan“ ohne Netz (Cache Storage): der eigene Plan, die Seite und ihre Dateien. Ausgeliefert
// wird er von src/service-worker, der ihn beim Abmelden auch löscht. Geprüft von scripts/check-offline.ts.
export const CACHE = 'mein-plan';
export const PLAN_PAGE = '/plan';
const DATA = '/offline/plan.json';

const available = () => 'caches' in globalThis;
const quiet = (e: unknown) => console.warn('[offline]', e);

export async function forgetPlan(): Promise<void> {
	if (available()) await caches.delete(CACHE).catch(quiet);
}

// Am selben Gerät war vorher jemand anderes angemeldet: nichts davon behalten
export async function forgetOthers(email: string | null): Promise<void> {
	if (!(await readPlan(email))) await forgetPlan();
}

export async function readPlan<T>(email: string | null): Promise<{ at: Date; plan: T } | null> {
	if (!available()) return null;
	try {
		const hit = await caches.match(DATA, { cacheName: CACHE });
		const data = hit && ((await hit.json()) as { email: string | null; at: string; plan: T });
		return data && data.email === email ? { at: new Date(data.at), plan: data.plan } : null;
	} catch (e) {
		quiet(e);
		return null;
	}
}

let pageKept = false;
export async function keepPlan(email: string | null, plan: unknown): Promise<void> {
	// Im Dev-Server gibt es keinen Service Worker, der es ausliefert
	if (!available() || import.meta.env.DEV) return;
	try {
		await forgetOthers(email);
		const cache = await caches.open(CACHE);
		await cache.put(DATA, Response.json({ email, at: new Date(), plan }));
		if (!pageKept) pageKept = await keepPage(cache);
	} catch (e) {
		quiet(e);
	}
}

// Die Seite frisch vom Server und alle Dateien, die sie nennt oder dieser Tab geladen hat (Schriften).
// Die Seite kommt zuletzt: So passt sie immer zu den gespeicherten Dateien.
async function keepPage(cache: Cache): Promise<boolean> {
	const page = await fetch(PLAN_PAGE);
	// Umgeleitet = Anmeldung abgelaufen
	if (!page.ok || page.redirected) return false;
	const html = await page.clone().text();
	const wanted = new Set([
		...[...html.matchAll(/_app\/[\w./-]+\.(?:js|css)/g)].map((m) => `/${m[0]}`),
		...performance
			.getEntriesByType('resource')
			.map((r) => new URL(r.name))
			.filter((u) => u.origin === location.origin && /^\/(_app|maskottchen)\//.test(u.pathname))
			.map((u) => u.pathname)
	]);
	const have = new Set((await cache.keys()).map((r) => new URL(r.url).pathname));
	await cache.addAll([...wanted].filter((p) => !have.has(p) || !p.includes('/immutable/')));
	await cache.put(PLAN_PAGE, page);
	// Dateien früherer Versionen
	for (const p of have) if (p.startsWith('/_app/') && !wanted.has(p)) await cache.delete(p);
	return true;
}
