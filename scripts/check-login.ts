// Prüft den Login gegen die laufende App und den Mock-OIDC: Rückkehr, Ablehnung, Erneuern, Abmelden.
//   bun --env-file=.env.oidc scripts/check-login.ts
import { ADMIN, BASE, check, failed, login, request, type Session } from './devSession';

const isIn = async (s: Session) => (await request(s, `${BASE}/ablauf`)).status === 200;
const names = (s: Session) => [...s.cookies.keys()].filter((n) => /token/i.test(n));
const verified = { email: ADMIN, email_verified: true };

const back = await login(ADMIN, verified, '/login?returnTo=%2Fpersonen%3Fx%3D1');
check('zurück zur gewünschten Seite', back.at === `${BASE}/personen?x=1`, back.at);
for (const evil of ['https://evil.example/', '//evil.example', '/\\evil.example']) {
	const s = await login(ADMIN, verified, `/login?returnTo=${encodeURIComponent(evil)}`);
	check(`kein fremdes Ziel nach dem Login: ${evil}`, new URL(s.at!).origin === BASE, s.at);
}

// Browser holen auf der Anmeldeseite /favicon.ico; das darf die laufende Anmeldung nicht überschreiben.
const waiting: Session = { cookies: new Map() };
await request(waiting, `${BASE}/login`);
const before = JSON.stringify([...waiting.cookies]);
const icon = await request(waiting, `${BASE}/favicon.ico`);
if (icon.headers.has('location'))
	await request(waiting, new URL(icon.headers.get('location')!, BASE).href);
check(
	'Favicon stört die laufende Anmeldung nicht',
	JSON.stringify([...waiting.cookies]) === before
);

for (const [claims, fehler] of [
	[{ email: ADMIN, email_verified: false }, 'nicht-bestaetigt'],
	[{ email_verified: true }, 'keine-email']
] as const) {
	const s = await login('irgendwer', claims);
	check(`abgelehnt: ${fehler}`, s.at === `${BASE}/login?fehler=${fehler}`, s.at);
	check(`danach keine Sitzung: ${fehler}`, !(await isIn(s)));
}

const upper = await login('x', { email: ` ${ADMIN.toUpperCase()} `, email_verified: true });
check('Schreibweise der E-Mail egal', await isIn(upper));

const forged = await login(ADMIN);
for (const n of names(forged))
	forged.cookies.set(n, `${forged.cookies.get(n)!.slice(0, -6)}AAAAAA`);
check('veränderte Tokens gelten nicht', !(await isIn(forged)));

// Abgelaufen heißt: nur das Refresh-Token hilft noch. Mehrere Anfragen gleichzeitig wie beim Laden einer Seite.
const old = await login(ADMIN);
const access = names(old).find((n) => /access/i.test(n))!;
for (const n of names(old)) if (!/refresh/i.test(n)) old.cookies.delete(n);
const copies = Array.from({ length: 6 }, () => ({ cookies: new Map(old.cookies) }));
const alive = await Promise.all(copies.map(isIn));
check('abgelaufene Sitzung wird erneuert', alive.every(Boolean), alive);
const renewed = new Set(copies.map((c) => c.cookies.get(access)));
check('gleichzeitige Anfragen erneuern nur einmal', renewed.size === 1 && !renewed.has(undefined));

const out = await login(ADMIN);
const res = await request(out, `${BASE}/logout`);
const target = new URL(res.headers.get('location') ?? '', BASE);
check('Abmelden löscht die Sitzung sofort', names(out).length === 0, names(out));
check(
	'Abmelden geht über den Anbieter und kommt zurück',
	target.origin !== BASE &&
		target.searchParams.get('post_logout_redirect_uri') === `${BASE}/auth/logout-callback`,
	target.href
);

console.log(failed() ? `\n${failed()} Prüfung(en) fehlgeschlagen` : '\nalle Prüfungen ok');
process.exit(failed() ? 1 : 0);
