// Gemeinsame Helfer der Checks gegen den laufenden Dev-Server: Login über den Mock-OIDC, GraphQL, Ergebnis.
import type { Page } from 'playwright-core';

export const BASE = process.env.BASE_URL ?? process.argv[2] ?? 'http://localhost:8888';
export const ADMIN = (process.env.ADMIN_EMAILS ?? '').split(',')[0]?.trim();
if (!ADMIN) throw new Error('ADMIN_EMAILS fehlt (z. B. --env-file=.env.oidc)');

// at: wo der Login endete
export type Session = { cookies: Map<string, string>; at?: string };
export type Result = { data?: Record<string, any>; errors?: { message: string }[] };

export async function request(s: Session, url: string, init: RequestInit = {}): Promise<Response> {
	const headers = new Headers(init.headers);
	headers.set('cookie', [...s.cookies].map(([k, v]) => `${k}=${v}`).join('; '));
	const res = await fetch(url, { ...init, headers, redirect: 'manual' });
	for (const c of res.headers.getSetCookie()) {
		const [pair] = c.split(';');
		const i = pair.indexOf('=');
		if (/;\s*max-age=0/i.test(c)) s.cookies.delete(pair.slice(0, i));
		else s.cookies.set(pair.slice(0, i), pair.slice(i + 1));
	}
	return res;
}

// Das Konto beim Mock; absichtlich nicht die E-Mail selbst, wie bei GUARD.
export const subOf = (email: string) => `konto-${email}`;

// Login wie im Browser: App -> /login -> Mock-Anmeldeseite (Formular) -> Callback -> App.
export async function login(
	email: string,
	claims: object = { email, email_verified: true },
	start = '/ablauf'
): Promise<Session> {
	const s: Session = { cookies: new Map() };
	let url = `${BASE}${start}`;
	for (let i = 0; i < 10; i++) {
		const isMockLogin = url.includes('/authorize');
		const res = isMockLogin
			? await request(s, url, {
					method: 'POST',
					headers: { 'content-type': 'application/x-www-form-urlencoded' },
					body: new URLSearchParams({
						params: JSON.stringify(Object.fromEntries(new URL(url).searchParams)),
						custom: '1',
						custom_sub: subOf(email),
						custom_claims: JSON.stringify(claims)
					})
				})
			: await request(s, url);
		const next = res.headers.get('location');
		if (!next) {
			if (res.status !== 200)
				throw new Error(`Login für ${email} endete mit ${res.status} bei ${url}`);
			s.at = url;
			return s;
		}
		url = new URL(next, url).toString();
	}
	throw new Error(`Login für ${email}: zu viele Weiterleitungen`);
}

/** Anmelden wie ein Mensch, über die Login-Seite des Mocks. */
export async function signInOn(page: Page, email: string): Promise<void> {
	await page.goto(`${BASE}/login`);
	const sub = page.locator('#custom_sub');
	if (!(await sub.isVisible())) await page.locator('details summary').first().click();
	await sub.fill(subOf(email));
	await page.fill('#custom_claims', JSON.stringify({ email, email_verified: true }));
	await page.click('button[name=custom]');
	await page.waitForURL(new RegExp(`^${BASE}`));
}

const OIDC = process.env.OIDC_URL ?? process.env.AUTH_OIDC_ISSUER ?? 'http://127.0.0.1:9400/oidc';

/**
 * Ein Access-Token, wie GUARD es einem KI-Assistenten nach der Anmeldung gibt. Der Mock stellt Tokens für
 * eine andere Resource nur über den Token-Tausch aus. `actor`: das Token nennt, wer als die Person handelt.
 */
export async function assistantToken(
	email: string,
	{ client = 'check-assistent', resource = `${BASE}/mcp`, actor = '' } = {}
): Promise<string> {
	const token = async (form: Record<string, string>) => {
		const res = await fetch(`${OIDC}/token`, { method: 'POST', body: new URLSearchParams(form) });
		if (!res.ok) throw new Error(`Mock-Token: ${await res.text()}`);
		return ((await res.json()) as { access_token: string }).access_token;
	};
	const machine = (id: string) =>
		token({ grant_type: 'client_credentials', client_id: id, client_secret: 'check' });
	const res = await fetch(`${OIDC.replace(/\/oidc$/, '')}/api/subject-tokens`, {
		method: 'POST',
		headers: {
			authorization: `Bearer ${await machine('m2m')}`,
			'content-type': 'application/json'
		},
		body: JSON.stringify({ userId: subOf(email) })
	});
	const { subjectToken } = (await res.json()) as { subjectToken: string };
	return token({
		grant_type: 'urn:ietf:params:oauth:grant-type:token-exchange',
		client_id: client,
		subject_token: subjectToken,
		subject_token_type: 'urn:ietf:params:oauth:token-type:access_token',
		resource,
		...(actor && {
			actor_token: await machine(actor),
			actor_token_type: 'urn:ietf:params:oauth:token-type:access_token'
		})
	});
}

export async function gql(
	s: Session,
	query: string,
	variables: Record<string, unknown> = {}
): Promise<Result> {
	const res = await request(s, `${BASE}/api/graphql`, {
		method: 'POST',
		headers: { 'content-type': 'application/json' },
		body: JSON.stringify({ query, variables })
	});
	return res.json();
}

// Für Aufbau und Aufräumen: Fehler hier sind ein Problem des Checks, nicht der Regeln.
export async function must(s: Session, query: string, variables: Record<string, unknown> = {}) {
	const r = await gql(s, query, variables);
	if (r.errors) throw new Error(`${query.trim().split('\n')[0]}: ${r.errors[0].message}`);
	return r.data!;
}

let failures = 0;
export const failed = () => failures;
export function check(name: string, ok: boolean, detail?: unknown) {
	console.log(
		`${ok ? 'ok  ' : 'FAIL'} ${name}${ok || detail === undefined ? '' : `  -> ${JSON.stringify(detail)}`}`
	);
	if (!ok) failures++;
}
