// Login über Auth.js, wie im Mitgliederhub. Der Anbieter kommt aus AUTH_PROVIDER:
//   oidc   - ein beliebiger OIDC-Anbieter (AUTH_OIDC_ISSUER/_ID/_SECRET); Callback <origin>/auth/callback/oidc
//   google - Google-Konten (AUTH_GOOGLE_ID/_SECRET, optional AUTH_GOOGLE_HOSTED_DOMAIN=dmun.de);
//            Callback <origin>/auth/callback/google
// Die Sitzung ist ein verschlüsseltes Cookie (JWT, AUTH_SECRET), keine Datenbankzeile. Die App
// braucht daraus nur die bestätigte E-Mail-Adresse - Rechte kommen aus den Rollen.
import { Auth, createActionURL, raw, skipCSRFCheck } from '@auth/core';
import type { CookieOption } from '@auth/core/types';
import { SvelteKitAuth, type SvelteKitAuthConfig } from '@auth/sveltekit';
import Google from '@auth/sveltekit/providers/google';
import { redirect, type RequestEvent } from '@sveltejs/kit';
import { env } from '$env/dynamic/private';

const providerId = () => (env.AUTH_PROVIDER === 'google' ? 'google' : 'oidc');

function provider(): SvelteKitAuthConfig['providers'][number] {
	if (providerId() === 'google') {
		return Google({
			clientId: env.AUTH_GOOGLE_ID,
			clientSecret: env.AUTH_GOOGLE_SECRET,
			// Nur ein Hinweis an Googles Kontoauswahl; geprüft wird im signIn-Callback.
			authorization: {
				params: {
					prompt: 'select_account',
					...(env.AUTH_GOOGLE_HOSTED_DOMAIN ? { hd: env.AUTH_GOOGLE_HOSTED_DOMAIN } : {})
				}
			}
		});
	}
	return {
		id: 'oidc',
		name: 'Login',
		type: 'oidc',
		issuer: env.AUTH_OIDC_ISSUER,
		clientId: env.AUTH_OIDC_ID,
		clientSecret: env.AUTH_OIDC_SECRET,
		authorization: { params: { scope: 'openid email profile' } },
		checks: ['pkce', 'state']
	};
}

function config(): SvelteKitAuthConfig {
	return {
		providers: [provider()],
		secret: env.AUTH_SECRET,
		// Läuft hinter einem Proxy; die Herkunft kommt aus ORIGIN bzw. den Proxy-Headern.
		trustHost: true,
		basePath: '/auth',
		skipCSRFCheck,
		session: { strategy: 'jwt', maxAge: 7 * 24 * 3600 },
		pages: { signIn: '/login', error: '/login' },
		callbacks: {
			signIn({ profile }) {
				if (!profile?.email) return '/login?fehler=keine-email';
				if (profile.email_verified === false) return '/login?fehler=nicht-bestaetigt';
				const domain = env.AUTH_GOOGLE_HOSTED_DOMAIN;
				if (providerId() === 'google' && domain && profile.hd !== domain)
					return '/login?fehler=domain';
				return true;
			},
			jwt({ token, profile }) {
				if (profile?.email) token.email = String(profile.email).trim().toLowerCase();
				return token;
			},
			session({ session, token }) {
				if (session.user) session.user.email = token.email ?? '';
				return session;
			}
		}
	};
}

let cached: SvelteKitAuthConfig | undefined;
// Erst bei der ersten Anfrage gebaut: beim `vite build` gibt es keine Konfiguration.
const getConfig = () => (cached ??= config());

export const { handle: authHandle } = SvelteKitAuth(async () => getConfig());

export async function sessionEmail(event: RequestEvent): Promise<string | null> {
	const session = await event.locals.auth();
	return session?.user?.email?.trim().toLowerCase() || null;
}

// Auth.js startet An- und Abmeldung nur per POST mit Formular. Diese Helfer rufen die Aktion
// serverseitig auf, damit /login und /logout einfache Links bleiben (wie im Mitgliederhub).
async function runAction(
	event: RequestEvent,
	path: string,
	body: URLSearchParams
): Promise<string> {
	const cfg = getConfig();
	const headers = new Headers(event.request.headers);
	headers.set('Content-Type', 'application/x-www-form-urlencoded');
	const [action, ...rest] = path.split('/') as ['signin' | 'signout', ...string[]];
	const base = createActionURL(action, event.url.protocol, headers, env, cfg);
	const res = await Auth(
		new Request([base.toString(), ...rest].join('/'), { method: 'POST', headers, body }),
		{ ...cfg, raw }
	);
	for (const cookie of (res.cookies ?? []) as (CookieOption & { value: string })[]) {
		event.cookies.set(cookie.name, cookie.value, { path: '/', ...cookie.options });
	}
	return res.redirect ?? '/';
}

// Nur Pfade dieser App - sonst wäre /login?returnTo=https://böse.example ein offener Redirect.
function safeReturnTo(value: string | null): string {
	return value && value.startsWith('/') && !value.startsWith('//') && !value.startsWith('/\\')
		? value
		: '/';
}

export async function startSignIn(event: RequestEvent, returnTo: string): Promise<never> {
	redirect(
		302,
		await runAction(
			event,
			`signin/${providerId()}`,
			new URLSearchParams({ callbackUrl: safeReturnTo(returnTo) })
		)
	);
}

export async function signOut(event: RequestEvent): Promise<never> {
	await runAction(event, 'signout', new URLSearchParams({ callbackUrl: '/' }));
	redirect(302, '/');
}
