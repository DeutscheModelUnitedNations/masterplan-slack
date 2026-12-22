// Global Admins melden sich als eine andere Person an, um zu sehen, was sie sieht (wie im DELEGATOR):
// Logtos Management-API gibt ein Einmal-Token für das Konto, das tauscht die App gegen Tokens, die auch
// den Global Admin nennen („act“). Die Bibliothek bindet sie an dessen Sitzung und prüft sie bei jeder
// Anfrage; hooks.server.ts prüft dazu, ob beide noch dürfen. Es gelten nur die Rechte der anderen Person,
// ohne echten Slack-Versand, Rollen und KI-Zugang (impersonatedAccess).
import { error, type RequestEvent } from '@sveltejs/kit';
import { eq } from 'drizzle-orm';
import * as env from '$app/env/private';
import { db, schema } from '#api/db/db.ts';
import { globalAdminEmails } from './access.ts';
import { accountOfEmail } from './accounts.ts';
import { beginImpersonation, providerMetadata } from './auth.ts';

export const impersonationConfigured = () => !!env.AUTH_OIDC_M2M_ID && !!env.AUTH_OIDC_M2M_SECRET;

const TIMEOUT_MS = 10_000;

async function json(what: string, response: Response): Promise<Record<string, unknown>> {
	// Der Fehlertext kommt vom Anbieter und enthält keine Tokens
	if (!response.ok)
		throw new Error(`${what}: ${response.status} ${(await response.text()).slice(0, 500)}`);
	return response.json();
}

// Einmal-Token für ein Konto. Die Management-API liegt bei Logto neben dem Issuer: …/oidc → …/api
async function subjectTokenFor(sub: string): Promise<string> {
	const { issuer, token_endpoint } = await providerMetadata();
	const api = `${issuer.replace(/\/oidc\/?$/, '')}/api`;
	const { access_token } = await json(
		'Token für die Management-API',
		await fetch(token_endpoint!, {
			method: 'POST',
			headers: {
				authorization: `Basic ${btoa(`${env.AUTH_OIDC_M2M_ID}:${env.AUTH_OIDC_M2M_SECRET}`)}`
			},
			body: new URLSearchParams({
				grant_type: 'client_credentials',
				resource: env.AUTH_OIDC_M2M_RESOURCE ?? api,
				scope: 'all'
			}),
			signal: AbortSignal.timeout(TIMEOUT_MS)
		})
	);
	const { subjectToken } = await json(
		'Einmal-Token für das Konto',
		await fetch(`${api}/subject-tokens`, {
			method: 'POST',
			headers: { authorization: `Bearer ${access_token}`, 'content-type': 'application/json' },
			body: JSON.stringify({ userId: sub }),
			signal: AbortSignal.timeout(TIMEOUT_MS)
		})
	);
	if (typeof subjectToken !== 'string') throw new Error('Die Antwort enthält kein Einmal-Token.');
	return subjectToken;
}

export async function startImpersonation(event: RequestEvent, personId: number): Promise<void> {
	const { access, email: actor, impersonator } = event.locals;
	if (impersonator) error(409, 'Du bist schon als andere Person angemeldet. Beende das zuerst.');
	if (!access.globalAdmin) error(403, 'Das dürfen nur Global Admins.');
	if (!impersonationConfigured()) error(400, 'Dafür fehlen die Zugangsdaten für GUARD.');
	const [person] = await db
		.select({ email: schema.people.email })
		.from(schema.people)
		.where(eq(schema.people.id, personId));
	if (!person) error(404, 'Person nicht gefunden.');
	if (!person.email) error(400, 'Bei dieser Person ist keine E-Mail hinterlegt.');
	if (globalAdminEmails().includes(person.email))
		error(403, 'Als andere Global Admins kannst du dich nicht anmelden.');
	const sub = await accountOfEmail(person.email);
	if (!sub) error(409, 'Diese Person hat sich noch nie in TMK-Bot angemeldet.');
	try {
		await beginImpersonation(event, await subjectTokenFor(sub));
	} catch (e) {
		console.error('Impersonation failed to start', e);
		error(502, 'GUARD hat die Anmeldung als diese Person nicht erlaubt.');
	}
	console.info(`Impersonation started: ${actor} als ${person.email}`);
}
