// Login über einen OIDC-Anbieter (GUARD, also Logto) mit @m1212e/sveltekit-oidc, wie DELEGATOR und CHASE.
// Beim Anbieter eintragen: Redirect-URI <origin>/auth/login-callback, Post-Logout-URI <origin>/auth/logout-callback.
// Die Sitzung sind die Tokens des Anbieters in httpOnly-Cookies; jede Anfrage prüft sie. Die App braucht
// daraus nur die bestätigte E-Mail-Adresse - Rechte kommen aus den Rollen.
import { makeOIDC, type OIDC, type OIDCSession } from '@m1212e/sveltekit-oidc';
import { redirect, type RequestEvent } from '@sveltejs/kit';
import type { Handle } from '@sveltejs/kit/hooks';
import * as env from '$app/env/private';
import { rememberAccount } from './accounts.ts';
import { shareRefresh } from './sharedRefresh.ts';

const LOGIN_CALLBACK = '/auth/login-callback';
// So lange darf eine Sitzung ungenutzt bleiben; dazu begrenzt der Anbieter sie selbst.
const SESSION_SECONDS = 7 * 24 * 3600;
const SCOPE = 'openid profile email offline_access';

// Nur ein Anbieter auf dem eigenen Rechner (Mock-OIDC) darf ohne https laufen; die Cookies sind dann ohne „Secure“.
function isLocalProvider(): boolean {
	const url = URL.parse(env.AUTH_OIDC_ISSUER ?? '');
	return url?.protocol === 'http:' && ['localhost', '127.0.0.1', '[::1]'].includes(url.hostname);
}

// null = darf hinein, sonst der Grund für /login?fehler=…
function refusal(session: OIDCSession): string | null {
	const { email, email_verified } = session.user as { email?: string; email_verified?: unknown };
	if (!email?.trim()) return 'keine-email';
	return email_verified === false || email_verified === 'false' ? 'nicht-bestaetigt' : null;
}

const emailIn = (session: OIDCSession) => session.user.email!.trim().toLowerCase();

async function connect(): Promise<OIDC> {
	const oidc = await makeOIDC({
		issuer: env.AUTH_OIDC_ISSUER ?? '',
		clientId: env.AUTH_OIDC_ID ?? '',
		clientSecret: env.AUTH_OIDC_SECRET,
		// Logto stellt damit Access-Tokens aus, die sich ohne Rückfrage beim Anbieter prüfen lassen
		resource: env.AUTH_OIDC_RESOURCE || undefined,
		// Logto gibt nur damit ein Refresh-Token heraus (OIDC Core §11)
		prompt: 'consent',
		scope: SCOPE,
		development: isLocalProvider(),
		sessionMaxAge: SESSION_SECONDS,
		loginCallbackRoute: LOGIN_CALLBACK,
		// Welche Seiten offen sind, entscheidet hooks.server.ts
		authenticatedRoutes: () => false,
		// Bearer-Tokens gibt es nur unter /mcp, und das prüft seine eigenen
		allowBearerToken: false,
		async userLoggedInSuccessfully(session) {
			const fehler = refusal(session);
			if (fehler) redirect(302, `/login?fehler=${fehler}`);
			await rememberAccount(session.user.sub, emailIn(session));
		}
	});
	oidc.core.processTokens = shareRefresh(oidc.core.processTokens);
	return oidc;
}

let connected: Promise<OIDC> | undefined;
// Erst bei der ersten Anfrage: Beim `vite build` gibt es keine Konfiguration, und ein kurz nicht
// erreichbarer Anbieter soll den Start nicht verhindern. Nach einem Fehler versucht es die nächste neu.
function provider(): Promise<OIDC> {
	return (connected ??= connect().catch((e) => {
		connected = undefined;
		throw e;
	}));
}

export const providerMetadata = async () => (await provider()).core.configuration.serverMetadata();

export const authHandle: Handle = async (input) => (await provider()).handle(input);

/** Die eigene Adresse, auch wer gerade als andere Person angemeldet ist. */
export function sessionEmail(event: RequestEvent): string | null {
	const session = event.locals.oidc?.impersonator ?? event.locals.oidc;
	if (!session || refusal(session)) return null;
	return emailIn(session);
}

// Nur Pfade dieser App - sonst wäre /login?returnTo=https://böse.example ein offener Redirect.
function safeReturnTo(value: string | null): string {
	return value && value.startsWith('/') && !value.startsWith('//') && !value.startsWith('/\\')
		? value
		: '/';
}

// Wie redirectToSignin der Bibliothek, nur mit eigenem Ziel (die kehrt immer zur aufgerufenen Seite zurück).
export async function startSignIn(event: RequestEvent, returnTo: string): Promise<never> {
	const oidc = await provider();
	const { authorizationUrl, codeVerifier, state } = await oidc.core.startSignin({
		redirectUri: `${event.url.origin}${LOGIN_CALLBACK}`,
		returnTo: safeReturnTo(returnTo),
		scope: SCOPE
	});
	const cookie = {
		path: '/',
		httpOnly: true,
		sameSite: 'lax',
		secure: !isLocalProvider(),
		maxAge: 300
	} as const;
	event.cookies.set(oidc.cookieNames.codeVerifier, codeVerifier, cookie);
	event.cookies.set(oidc.cookieNames.state, state, cookie);
	redirect(302, authorizationUrl, { external: [authorizationUrl.origin] });
}

/** Das Konto, als das die Sitzung gerade handelt; null = als sie selbst. */
export const impersonatedAccount = (event: RequestEvent): string | null =>
	event.locals.oidc?.impersonator ? event.locals.oidc.user.sub : null;

// Logto nimmt als „actor“ nur ein Access-Token ohne Resource. Mit AUTH_OIDC_RESOURCE ist das der Sitzung
// eines dafür; dann holt das Refresh-Token ein einfaches (und wird dabei womöglich ersetzt).
async function actorToken(event: RequestEvent, oidc: OIDC): Promise<string> {
	const { accessToken, refreshToken } = event.locals.oidc!.tokens;
	if (!env.AUTH_OIDC_RESOURCE && accessToken) return accessToken;
	if (!refreshToken) throw new Error('Die Sitzung hat kein Refresh-Token.');
	const fresh = await oidc.core.client.refreshTokenGrant(oidc.core.configuration, refreshToken);
	if (fresh.refresh_token && fresh.refresh_token !== refreshToken)
		event.cookies.set(oidc.cookieNames.refreshToken, fresh.refresh_token, {
			path: '/',
			httpOnly: true,
			sameSite: 'lax',
			secure: !isLocalProvider(),
			maxAge: SESSION_SECONDS
		});
	return fresh.access_token;
}

/** Tauscht ein Einmal-Token gegen Tokens der anderen Person. Rechte prüft services/impersonation.ts. */
export async function beginImpersonation(event: RequestEvent, subjectToken: string): Promise<void> {
	const oidc = await provider();
	const { access_token, id_token } = await oidc.core.exchangeToken({
		subjectToken,
		actorToken: await actorToken(event, oidc),
		resource: env.AUTH_OIDC_RESOURCE
	});
	await oidc.startImpersonation(event, { access_token, id_token });
}

export async function endImpersonation(event: RequestEvent): Promise<void> {
	(await provider()).stopImpersonation(event);
}

// Meldet auch beim Anbieter ab. Die Cookies sind sofort weg, auch wenn der Browser nicht zurückkommt.
export async function signOut(event: RequestEvent): Promise<never> {
	const oidc = await provider();
	const url = await oidc.getLogoutUrl(event);
	for (const name of Object.values(oidc.cookieNames)) event.cookies.delete(name, { path: '/' });
	redirect(302, url, { external: [url.origin] });
}
