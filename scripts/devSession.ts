// Gemeinsame Helfer der Checks gegen den laufenden Dev-Server: Login über den Mock-OIDC, GraphQL, Ergebnis.
export const BASE = process.env.BASE_URL ?? process.argv[2] ?? 'http://localhost:8888';
export const ADMIN = (process.env.ADMIN_EMAILS ?? '').split(',')[0]?.trim();
if (!ADMIN) throw new Error('ADMIN_EMAILS fehlt (z.B. --env-file=.env.oidc)');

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
						username: email,
						claims: JSON.stringify({
							...claims,
							// Für welche App das Token ist; Logto setzt das selbst, der Mock nicht
							azp: new URL(url).searchParams.get('client_id')
						})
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
