// TMK-Bot als OAuth-2.1-Server für KI-Assistenten (MCP). Die Anmeldung selbst bleibt die der App
// (Auth.js, Google oder OIDC): /mcp/authorize verlangt die normale Sitzung und fragt nach Zustimmung.
// Danach gibt es
//   - ein Access-Token (JWT, HS256 mit MCP_SECRET, 1 Stunde, aud = <origin>/mcp, sub = E-Mail),
//   - ein Refresh-Token (30 Tage ab Zustimmung, nicht verlängert, bei jeder Nutzung neu).
// Clients registrieren sich selbst (RFC 7591), sind öffentlich (kein Geheimnis) und brauchen PKCE (S256).
import { createHash, randomBytes, randomUUID } from 'node:crypto';
import { and, eq, gt, lt, notExists } from 'drizzle-orm';
import { jwtVerify, SignJWT } from 'jose';
import { env } from '$env/dynamic/private';
import { db, schema } from '$api/db/db';

const { mcpClients, mcpGrants } = schema;

const ACCESS_SECONDS = 3600;
const GRANT_DAYS = 30;
const CODE_MS = 60_000;

export class OAuthFailure extends Error {
	constructor(
		readonly code: string,
		message: string,
		readonly status = 400
	) {
		super(message);
	}
}

const hash = (token: string) => createHash('sha256').update(token).digest('hex');
const secret = () => new TextEncoder().encode(env.MCP_SECRET);

/** Ob der MCP-Server an ist (MCP_SECRET gesetzt). */
export const mcpEnabled = () => (env.MCP_SECRET ?? '').length >= 32;

export const resourceOf = (origin: string) => `${origin}/mcp`;

export function protectedResourceMetadata(origin: string) {
	return {
		resource: resourceOf(origin),
		authorization_servers: [origin],
		bearer_methods_supported: ['header'],
		resource_name: 'TMK-Bot'
	};
}

export function authorizationServerMetadata(origin: string) {
	return {
		issuer: origin,
		authorization_endpoint: `${origin}/mcp/authorize`,
		token_endpoint: `${origin}/mcp/token`,
		registration_endpoint: `${origin}/mcp/register`,
		response_types_supported: ['code'],
		grant_types_supported: ['authorization_code', 'refresh_token'],
		code_challenge_methods_supported: ['S256'],
		token_endpoint_auth_methods_supported: ['none']
	};
}

// https überall; http nur für Programme auf dem eigenen Rechner (Claude Code, Inspector). Eigene
// App-Schemata (cursor://…) sind erlaubt, solange es keine Web-Schemata sind, die Skripte ausführen.
export function validRedirect(uri: string): boolean {
	let url: URL;
	try {
		url = new URL(uri);
	} catch {
		return false;
	}
	if (url.hash) return false;
	if (url.protocol === 'https:') return true;
	if (url.protocol === 'http:') return ['localhost', '127.0.0.1', '[::1]'].includes(url.hostname);
	return !['javascript:', 'data:', 'file:', 'blob:', 'vbscript:'].includes(url.protocol);
}

// Abgelaufene Grants und Clients ohne Grant (älter als ein Tag: Zustimmung nie erteilt, getrennt oder
// abgelaufen) entfernen. Läuft bei jeder Registrierung, denn nur dabei kommt etwas dazu.
async function cleanUp() {
	await db.delete(mcpGrants).where(lt(mcpGrants.expiresAt, new Date()));
	await db
		.delete(mcpClients)
		.where(
			and(
				lt(mcpClients.createdAt, new Date(Date.now() - 86_400_000)),
				notExists(db.select().from(mcpGrants).where(eq(mcpGrants.clientId, mcpClients.id)))
			)
		);
}

export async function registerClient(body: unknown) {
	const meta = (body ?? {}) as { redirect_uris?: unknown; client_name?: unknown };
	const uris = Array.isArray(meta.redirect_uris)
		? meta.redirect_uris.filter((u): u is string => typeof u === 'string')
		: [];
	if (uris.length === 0 || uris.length > 5 || uris.some((u) => u.length > 500 || !validRedirect(u)))
		throw new OAuthFailure(
			'invalid_redirect_uri',
			'redirect_uris: 1-5 https URLs (http only for localhost).'
		);
	const name =
		typeof meta.client_name === 'string' && meta.client_name.trim()
			? meta.client_name.trim().slice(0, 100)
			: 'KI-Assistent';
	await cleanUp().catch((e) => console.error('MCP cleanup failed', e));
	const id = randomUUID();
	await db.insert(mcpClients).values({ id, name, redirectUris: uris });
	return {
		client_id: id,
		client_id_issued_at: Math.floor(Date.now() / 1000),
		client_name: name,
		redirect_uris: uris,
		token_endpoint_auth_method: 'none',
		grant_types: ['authorization_code', 'refresh_token'],
		response_types: ['code']
	};
}

export async function getClient(id: string) {
	const [client] = await db.select().from(mcpClients).where(eq(mcpClients.id, id));
	return client;
}

export interface AuthorizeRequest {
	clientId: string;
	redirectUri: string;
	codeChallenge: string;
	state: string | null;
}

/**
 * Prüft eine Anfrage an /mcp/authorize. Fehler bei Client oder redirect_uri dürfen nicht
 * zurückgeleitet werden (sonst wäre das ein offener Redirect) - die zeigt die Seite selbst an.
 */
export async function checkAuthorize(params: URLSearchParams, origin: string) {
	const clientId = params.get('client_id') ?? '';
	const client = clientId ? await getClient(clientId) : undefined;
	if (!client)
		return {
			fatal: 'Unbekannter Client. Bitte die Verbindung im KI-Assistenten neu einrichten.'
		} as const;
	const redirectUri =
		params.get('redirect_uri') ?? (client.redirectUris.length === 1 ? client.redirectUris[0] : '');
	if (!client.redirectUris.includes(redirectUri))
		return { fatal: 'Die Rücksprungadresse passt nicht zum Client.' } as const;
	const state = params.get('state');
	const fail = (code: string, description: string) =>
		({ redirect: errorRedirect(redirectUri, state, code, description) }) as const;
	if (params.get('response_type') !== 'code')
		return fail('unsupported_response_type', 'Only response_type=code.');
	const codeChallenge = params.get('code_challenge') ?? '';
	if (
		params.get('code_challenge_method') !== 'S256' ||
		!/^[A-Za-z0-9_-]{43,128}$/.test(codeChallenge)
	)
		return fail('invalid_request', 'PKCE with S256 is required.');
	const resource = params.get('resource');
	if (resource && resource.replace(/\/$/, '') !== resourceOf(origin))
		return fail('invalid_target', 'Unknown resource.');
	return {
		client,
		request: { clientId, redirectUri, codeChallenge, state } satisfies AuthorizeRequest
	} as const;
}

export function errorRedirect(
	redirectUri: string,
	state: string | null,
	code: string,
	description?: string
) {
	const url = new URL(redirectUri);
	url.searchParams.set('error', code);
	if (description) url.searchParams.set('error_description', description);
	if (state) url.searchParams.set('state', state);
	return url.href;
}

// ponytail: Codes nur im Speicher - reicht für einen Container. Bei mehreren Instanzen in die DB.
const codes = new Map<string, AuthorizeRequest & { email: string; expires: number }>();

export function issueCode(request: AuthorizeRequest, email: string) {
	for (const [key, value] of codes) if (value.expires < Date.now()) codes.delete(key);
	const code = randomBytes(32).toString('base64url');
	codes.set(code, { ...request, email, expires: Date.now() + CODE_MS });
	const url = new URL(request.redirectUri);
	url.searchParams.set('code', code);
	if (request.state) url.searchParams.set('state', request.state);
	return url.href;
}

async function accessToken(origin: string, email: string, grantId: number, clientId: string) {
	return new SignJWT({ gid: grantId, client_id: clientId })
		.setProtectedHeader({ alg: 'HS256' })
		.setSubject(email)
		.setIssuer(origin)
		.setAudience(resourceOf(origin))
		.setIssuedAt()
		.setExpirationTime(`${ACCESS_SECONDS}s`)
		.sign(secret());
}

async function tokens(
	origin: string,
	grant: { id: number; email: string; clientId: string; expiresAt: Date },
	refresh: string
) {
	return {
		access_token: await accessToken(origin, grant.email, grant.id, grant.clientId),
		token_type: 'Bearer',
		expires_in: ACCESS_SECONDS,
		refresh_token: refresh
	};
}

/** /mcp/token: Code gegen Tokens tauschen oder ein Refresh-Token einlösen. */
export async function exchange(form: URLSearchParams, origin: string) {
	const grantType = form.get('grant_type');
	const clientId = form.get('client_id') ?? '';
	const refresh = randomBytes(32).toString('base64url');

	if (grantType === 'authorization_code') {
		const code = form.get('code') ?? '';
		const entry = codes.get(code);
		codes.delete(code);
		if (!entry || entry.expires < Date.now())
			throw new OAuthFailure('invalid_grant', 'The code is invalid or expired.');
		if (entry.clientId !== clientId)
			throw new OAuthFailure('invalid_grant', 'The code belongs to another client.');
		if ((form.get('redirect_uri') ?? entry.redirectUri) !== entry.redirectUri)
			throw new OAuthFailure('invalid_grant', 'redirect_uri does not match.');
		const verifier = form.get('code_verifier') ?? '';
		if (createHash('sha256').update(verifier).digest('base64url') !== entry.codeChallenge)
			throw new OAuthFailure('invalid_grant', 'PKCE verification failed.');
		const [grant] = await db
			.insert(mcpGrants)
			.values({
				clientId,
				email: entry.email,
				refreshHash: hash(refresh),
				expiresAt: new Date(Date.now() + GRANT_DAYS * 86_400_000)
			})
			.returning();
		return tokens(origin, grant, refresh);
	}

	if (grantType === 'refresh_token') {
		const [grant] = await db
			.update(mcpGrants)
			.set({ refreshHash: hash(refresh), lastUsedAt: new Date() })
			.where(
				and(
					eq(mcpGrants.refreshHash, hash(form.get('refresh_token') ?? '')),
					eq(mcpGrants.clientId, clientId),
					gt(mcpGrants.expiresAt, new Date())
				)
			)
			.returning();
		if (!grant)
			throw new OAuthFailure('invalid_grant', 'The refresh token is invalid, expired or revoked.');
		return tokens(origin, grant, refresh);
	}

	throw new OAuthFailure('unsupported_grant_type', 'Only authorization_code and refresh_token.');
}

export interface McpPrincipal {
	email: string;
	clientId: string;
	clientName: string;
}

/**
 * Prüft das Bearer-Token einer MCP-Anfrage; undefined = ungültig, abgelaufen oder widerrufen.
 * Der Grant wird bei jedem Aufruf nachgeschlagen, damit Widerrufen sofort wirkt.
 */
export async function verifyAccess(
	header: string | null,
	origin: string
): Promise<McpPrincipal | undefined> {
	const token = header?.match(/^Bearer\s+(.+)$/i)?.[1];
	if (!token) return undefined;
	try {
		const { payload } = await jwtVerify(token, secret(), {
			issuer: origin,
			audience: resourceOf(origin),
			algorithms: ['HS256']
		});
		if (typeof payload.sub !== 'string' || typeof payload.gid !== 'number') return undefined;
		const [grant] = await db
			.select({ email: mcpGrants.email, clientId: mcpGrants.clientId, name: mcpClients.name })
			.from(mcpGrants)
			.innerJoin(mcpClients, eq(mcpClients.id, mcpGrants.clientId))
			.where(and(eq(mcpGrants.id, payload.gid), gt(mcpGrants.expiresAt, new Date())));
		if (!grant || grant.email !== payload.sub) return undefined;
		return { email: grant.email, clientId: grant.clientId, clientName: grant.name };
	} catch {
		return undefined;
	}
}

export const CORS = {
	'Access-Control-Allow-Origin': '*',
	'Access-Control-Allow-Methods': 'GET, POST, DELETE, OPTIONS',
	'Access-Control-Allow-Headers':
		'Authorization, Content-Type, Accept, Mcp-Protocol-Version, Mcp-Session-Id, Last-Event-ID',
	'Access-Control-Expose-Headers': 'WWW-Authenticate, Mcp-Session-Id'
};

export const cors = (response: Response) => {
	const headers = new Headers(response.headers);
	for (const [name, value] of Object.entries(CORS)) headers.set(name, value);
	return new Response(response.body, {
		status: response.status,
		statusText: response.statusText,
		headers
	});
};

export const oauthJson = (body: unknown, status = 200) =>
	new Response(JSON.stringify(body), {
		status,
		headers: { 'content-type': 'application/json', 'cache-control': 'no-store', ...CORS }
	});
