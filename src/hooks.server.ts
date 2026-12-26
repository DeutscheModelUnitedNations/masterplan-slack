import { error, redirect, type RequestEvent } from '@sveltejs/kit';
import { building } from '$app/env';
import { sequence, type Handle, type ServerInit } from '@sveltejs/kit/hooks';
import { impersonatedAccess } from '#lib/permissions.ts';
import { emailOfAccount } from '#api/services/accounts.ts';
import {
	authHandle,
	endImpersonation,
	impersonatedAccount,
	sessionEmail
} from '#api/services/auth.ts';
import { globalAdminEmails, loadAccess } from '#api/services/access.ts';
import { alertTick } from '#api/services/shuttleAlerts.ts';
import { closeStreams, isClosing } from '#api/services/live.ts';
import { purge } from '#api/services/trash.ts';
import { startShuttleBot } from '#api/services/shuttleBot.ts';
import { startSlackSockets, stopSlackSockets } from '#api/services/slackSocket.ts';

// Slack ruft diesen Pfad ohne Sitzung auf; dort prüft die Slack-Signatur, wer anfragt.
const SLACK = '/api/slack/';
// Kalender-Abo: Kalender-Apps haben keine Sitzung, der geheime Link selbst ist der Zugang.
const CALENDAR = '/kalender/';
// KI-Assistenten (MCP): /mcp prüft sein eigenes Bearer-Token, /.well-known nennt den Anmeldeserver.
const isMcpOpen = (pathname: string) => pathname === '/mcp' || pathname.startsWith('/.well-known/');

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
		!url.pathname.startsWith(SLACK)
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
	// Gibt es nicht (404), Browser fragen auf der Anmeldeseite trotzdem danach. Umgeleitet zu /login
	// begänne eine zweite Anmeldung, und die offene endete mit 400.
	pathname === '/favicon.ico' ||
	// Handbuch: öffentlich, die Bilder zeigen nur erfundene Demo-Daten
	pathname === '/hilfe' ||
	pathname.startsWith('/hilfe/') ||
	pathname.startsWith(SLACK) ||
	pathname.startsWith(CALENDAR) ||
	isMcpOpen(pathname);

const session: Handle = (input) =>
	isOpen(input.event.url.pathname) ? input.resolve(input.event) : authHandle(input);

// Als andere Person angemeldet? Bei jeder Anfrage neu: Sonst bliebe es dabei, wenn jemand kein*e Global
// Admin mehr ist oder die andere Person es inzwischen ist.
async function impersonated(event: RequestEvent, real: string | null): Promise<string | null> {
	const sub = impersonatedAccount(event);
	if (!sub || !real) return null;
	const admins = globalAdminEmails();
	const target = await emailOfAccount(sub);
	if (target && admins.includes(real) && !admins.includes(target)) return target;
	await endImpersonation(event);
	return null;
}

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

	const target = await impersonated(event, email);
	if (!target && event.request.headers.has('x-impersonating')) {
		const message =
			'Die Anmeldung als andere Person ist zu Ende, nichts wurde geändert. Bitte die Seite neu laden.';
		return Response.json({ message, errors: [{ message }] }, { status: 409 });
	}
	// Freigaben gelten der Person selbst, nicht wem sie gerade zusieht
	if (target && event.route.id?.startsWith('/freigabe'))
		error(403, 'Freigeben kann nur die Person selbst.');
	event.locals.email = target ?? email;
	if (target) event.locals.impersonator = email!;
	const access = await loadAccess(event.locals.email);
	event.locals.access = target ? impersonatedAccess(access) : access;
	const response = await resolve(event);
	// Keine Seite in fremden Rahmen: sonst ließe sich z. B. „Freigeben“ auf /freigabe unterschieben.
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
	const tidy = () => purge().catch((e) => console.error('Papierkorb nicht geleert:', e));
	tidy();
	setInterval(tidy, 24 * 3600_000).unref();
	process.once('sveltekit:shutdown', stopSlackSockets);
	process.once('SIGTERM', closeStreams);
	process.once('SIGINT', closeStreams);
};
