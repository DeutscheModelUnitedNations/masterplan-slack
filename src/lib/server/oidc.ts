import { error, type Cookies } from '@sveltejs/kit';
import { createHash, createHmac, randomBytes, timingSafeEqual } from 'node:crypto';
import { env } from '$env/dynamic/private';

// Login per OpenID Connect (Authorization Code Flow mit PKCE), aktiv sobald OIDC_ISSUER gesetzt ist.
// Ohne OIDC_ISSUER bleibt es beim Header der vorgeschalteten Middleware (siehe auth.ts).
// Die E-Mail kommt vom userinfo-Endpoint, abgefragt direkt beim Provider mit dem frisch getauschten
// Access Token - deshalb muss hier keine ID-Token-Signatur geprüft werden.

export const SESSION_COOKIE = 'tmk_session';
const TX_COOKIE = 'tmk_oidc_tx';
const SESSION_SECONDS = 7 * 24 * 3600;
const TX_SECONDS = 10 * 60;

export function oidcEnabled(): boolean {
	return !!env.OIDC_ISSUER;
}

function secret(): string {
	if (!env.SESSION_SECRET || env.SESSION_SECRET.length < 32) {
		error(500, 'SESSION_SECRET fehlt oder ist kürzer als 32 Zeichen.');
	}
	return env.SESSION_SECRET;
}

const b64url = (buf: Buffer) => buf.toString('base64url');

// Signierter Cookie-Wert: base64url(JSON).HMAC - nicht verschlüsselt, nur fälschungssicher.
function sign(payload: object, seconds: number): string {
	const body = b64url(Buffer.from(JSON.stringify({ ...payload, exp: Date.now() + seconds * 1000 })));
	return `${body}.${b64url(createHmac('sha256', secret()).update(body).digest())}`;
}

function verify<T>(value: string | undefined): T | null {
	const [body, mac] = value?.split('.') ?? [];
	if (!body || !mac) return null;
	const expected = createHmac('sha256', secret()).update(body).digest();
	const given = Buffer.from(mac, 'base64url');
	if (given.length !== expected.length || !timingSafeEqual(given, expected)) return null;
	const data = JSON.parse(Buffer.from(body, 'base64url').toString()) as T & { exp: number };
	return data.exp > Date.now() ? data : null;
}

export function sessionEmail(cookies: Cookies): string | null {
	return verify<{ email: string }>(cookies.get(SESSION_COOKIE))?.email ?? null;
}

interface Discovery {
	authorization_endpoint: string;
	token_endpoint: string;
	userinfo_endpoint: string;
	end_session_endpoint?: string;
}

let discovery: Promise<Discovery> | null = null;
function discover(): Promise<Discovery> {
	discovery ??= fetch(`${env.OIDC_ISSUER!.replace(/\/$/, '')}/.well-known/openid-configuration`)
		.then((r) => {
			if (!r.ok) throw new Error(`OIDC-Discovery fehlgeschlagen: HTTP ${r.status}`);
			return r.json();
		})
		.catch((e) => {
			discovery = null; // beim nächsten Login neu versuchen
			throw e;
		});
	return discovery;
}

const redirectUri = (url: URL) => `${url.origin}/auth/callback`;

// Nur Pfade dieser App - sonst wäre /auth/login?returnTo=https://böse.example ein offener Redirect.
function safeReturnTo(value: string | null): string {
	return value && value.startsWith('/') && !value.startsWith('//') && !value.startsWith('/\\') ? value : '/';
}

export async function loginUrl(url: URL, cookies: Cookies): Promise<string> {
	const { authorization_endpoint } = await discover();
	const state = b64url(randomBytes(16));
	const verifier = b64url(randomBytes(32));
	cookies.set(TX_COOKIE, sign({ state, verifier, returnTo: safeReturnTo(url.searchParams.get('returnTo')) }, TX_SECONDS), {
		path: '/auth',
		maxAge: TX_SECONDS
	});
	const target = new URL(authorization_endpoint);
	target.search = new URLSearchParams({
		response_type: 'code',
		client_id: env.OIDC_CLIENT_ID ?? '',
		redirect_uri: redirectUri(url),
		scope: 'openid email profile',
		state,
		code_challenge: b64url(createHash('sha256').update(verifier).digest()),
		code_challenge_method: 'S256'
	}).toString();
	return target.toString();
}

// Callback: state prüfen, Code gegen Token tauschen, E-Mail holen, Session setzen. Gibt returnTo zurück.
export async function finishLogin(url: URL, cookies: Cookies): Promise<string> {
	const tx = verify<{ state: string; verifier: string; returnTo: string }>(cookies.get(TX_COOKIE));
	cookies.delete(TX_COOKIE, { path: '/auth' });
	if (url.searchParams.get('error')) error(401, `Login abgebrochen: ${url.searchParams.get('error')}`);
	if (!tx || tx.state !== url.searchParams.get('state')) error(400, 'Login-Vorgang abgelaufen oder ungültig, bitte neu anmelden.');

	const { token_endpoint, userinfo_endpoint } = await discover();
	const tokenRes = await fetch(token_endpoint, {
		method: 'POST',
		headers: { 'content-type': 'application/x-www-form-urlencoded' },
		body: new URLSearchParams({
			grant_type: 'authorization_code',
			code: url.searchParams.get('code') ?? '',
			redirect_uri: redirectUri(url),
			client_id: env.OIDC_CLIENT_ID ?? '',
			client_secret: env.OIDC_CLIENT_SECRET ?? '',
			code_verifier: tx.verifier
		})
	});
	if (!tokenRes.ok) error(401, `Token-Tausch fehlgeschlagen (HTTP ${tokenRes.status}).`);
	const { access_token } = (await tokenRes.json()) as { access_token: string };

	const infoRes = await fetch(userinfo_endpoint, { headers: { authorization: `Bearer ${access_token}` } });
	if (!infoRes.ok) error(401, `userinfo fehlgeschlagen (HTTP ${infoRes.status}).`);
	const info = (await infoRes.json()) as { email?: string; email_verified?: boolean | string };
	const email = info.email?.trim().toLowerCase();
	if (!email) error(403, 'Der Login-Provider hat keine E-Mail-Adresse geliefert.');
	if (info.email_verified === false || info.email_verified === 'false') error(403, 'E-Mail-Adresse ist nicht bestätigt.');

	cookies.set(SESSION_COOKIE, sign({ email }, SESSION_SECONDS), { path: '/', maxAge: SESSION_SECONDS });
	return tx.returnTo;
}

export async function logoutUrl(url: URL, cookies: Cookies): Promise<string> {
	cookies.delete(SESSION_COOKIE, { path: '/' });
	const { end_session_endpoint } = await discover();
	if (!end_session_endpoint) return '/';
	const target = new URL(end_session_endpoint);
	target.searchParams.set('client_id', env.OIDC_CLIENT_ID ?? '');
	target.searchParams.set('post_logout_redirect_uri', url.origin + '/');
	return target.toString();
}
