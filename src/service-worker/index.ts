// „Mein Plan“ ohne Netz. Mit Netz ändert sich nichts: Seiten kommen immer vom Server, nur Dateien mit Hash im
// Namen (unveränderlich) zuerst aus dem Speicher. Was gespeichert ist, legt #lib/offline an.
import { self } from '$app/service-worker';
import { CACHE, PLAN_PAGE } from '#lib/offline.ts';
import { VIEW_IDS } from '#lib/types.ts';

// So lange darf „Mein Plan“ bei schlechtem Netz auf sich warten lassen
const PATIENCE = 5000;
const VIEWS = new Set(['/', ...VIEW_IDS.map((v) => `/${v}`)]);

const saved = (request: Request | string) =>
	caches.match(request, { cacheName: CACHE, ignoreSearch: true });

async function view(request: Request, path: string): Promise<Response> {
	const plan = path === PLAN_PAGE;
	const net = fetch(request);
	const first = await Promise.race([
		net.catch(() => null),
		// Nur beim Plan selbst: Wer woanders hinwill, wartet lieber
		...(plan ? [new Promise<null>((r) => setTimeout(r, PATIENCE, null))] : [])
	]);
	if (first) return first;
	const page = await saved(PLAN_PAGE);
	if (!page) return net;
	return plan ? page : Response.redirect(PLAN_PAGE);
}

async function asset(request: Request, immutable: boolean): Promise<Response> {
	const hit = await saved(request);
	if (hit && immutable) return hit;
	return hit ? fetch(request).catch(() => hit) : fetch(request);
}

self.addEventListener('install', () => void self.skipWaiting());
self.addEventListener('activate', (event) => event.waitUntil(self.clients.claim()));
self.addEventListener('fetch', (event) => {
	const { request } = event;
	const url = new URL(request.url);
	if (request.method !== 'GET' || url.origin !== self.location.origin) return;
	if (url.pathname === '/logout') event.waitUntil(caches.delete(CACHE));
	else if (request.mode === 'navigate' && VIEWS.has(url.pathname))
		event.respondWith(view(request, url.pathname));
	else if (/^\/(_app|maskottchen)\//.test(url.pathname))
		event.respondWith(asset(request, url.pathname.startsWith('/_app/immutable/')));
});
