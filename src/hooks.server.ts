import { redirect } from '@sveltejs/kit';
import { building } from '$app/env';
import { sequence, type Handle, type ServerInit } from '@sveltejs/kit/hooks';
import { authHandle, sessionEmail } from '#api/services/auth.ts';
import { loadAccess } from '#api/services/access.ts';
import { alertTick } from '#api/services/shuttleAlerts.ts';
import { closeStreams, isClosing } from '#api/services/live.ts';
import { startShuttleBot } from '#api/services/shuttleBot.ts';
import { startSlackSockets, stopSlackSockets } from '#api/services/slackSocket.ts';

// Slack ruft diesen Pfad ohne Sitzung auf; dort prüft die Slack-Signatur, wer anfragt.
const SLACK = '/api/slack/';
// Kalender-Abo: Kalender-Apps haben keine Sitzung, der geheime Link selbst ist der Zugang.
const CALENDAR = '/kalender/';
// KI-Assistenten (MCP): /mcp prüft sein eigenes Bearer-Token, die OAuth-Endpunkte sind öffentlich.
// Nur /mcp/authorize verlangt die normale Sitzung - dort meldet sich die Person an.
const MCP_OPEN = ['/mcp', '/mcp/token', '/mcp/register'];
const isMcpOpen = (pathname: string) =>
	MCP_OPEN.includes(pathname) || pathname.startsWith('/.well-known/');

// Ersetzt SvelteKits eingebauten Schutz gegen fremde Formulare (in vite.config.ts abgeschaltet), weil
// der keine Ausnahme pro Pfad kennt und Slack formularcodiert ohne Origin sendet.
const sameOrigin: Handle = ({ event, resolve }) => {
	const { request, url } = event;
	const type = request.headers.get('content-type')?.split(';', 1)[0].trim().toLowerCase() ?? '';
	const form = [
		'application/x-www-form-urlencoded',
		'multipart/form-data',
		'text/plain',
		'application/x-sveltekit-formdata'
	].includes(type);
	if (
		form &&
		['POST', 'PUT', 'PATCH', 'DELETE'].includes(request.method) &&
		request.headers.get('origin') !== url.origin &&
		!url.pathname.startsWith(SLACK) &&
		url.pathname !== '/mcp/token'
	)
		return new Response(`Cross-site ${request.method} form submissions are forbidden`, {
			status: 403
		});
	return resolve(event);
};

// Ohne Sitzung erreichbar. Dort wird sie auch nicht gelesen: Diese Seiten gehen auch, wenn der Anbieter ausfällt.
const isOpen = (pathname: string) =>
	pathname === '/login' ||
	pathname === '/logout' ||
	pathname === '/healthz' ||
	// Handbuch: öffentlich, die Bilder zeigen nur erfundene Demo-Daten
	pathname === '/hilfe' ||
	pathname.startsWith('/hilfe/') ||
	pathname.startsWith(SLACK) ||
	pathname.startsWith(CALENDAR) ||
	isMcpOpen(pathname);

const session: Handle = (input) =>
	isOpen(input.event.url.pathname) ? input.resolve(input.event) : authHandle(input);

// Alles andere verlangt eine Sitzung. Danach die Rechte einmal pro Request laden.
const app: Handle = async ({ event, resolve }) => {
	const { pathname, search } = event.url;
	const email = sessionEmail(event);
	const open = isOpen(pathname);

	if (!email && !open) {
		if (pathname.startsWith('/api/'))
			return Response.json({ message: 'Nicht angemeldet.' }, { status: 401 });
		redirect(303, `/login?returnTo=${encodeURIComponent(pathname + search)}`);
	}

	event.locals.email = email;
	event.locals.access = await loadAccess(email);
	const response = await resolve(event);
	// Keine Seite in fremden Rahmen: sonst ließe sich z.B. „Verbinden“ auf /mcp/authorize unterschieben.
	response.headers.set('x-frame-options', 'DENY');
	response.headers.set('content-security-policy', "frame-ancestors 'none'");
	// Sonst kämen Browser beim Beenden über ihre offene Leitung immer wieder und hielten den Server auf.
	if (isClosing()) response.headers.set('connection', 'close');
	return response;
};

export const handle = sequence(sameOrigin, session, app);

export const init: ServerInit = () => {
	if (building) return;
	startShuttleBot(alertTick);
	startSlackSockets();
	process.once('sveltekit:shutdown', stopSlackSockets);
	process.once('SIGTERM', closeStreams);
	process.once('SIGINT', closeStreams);
};
