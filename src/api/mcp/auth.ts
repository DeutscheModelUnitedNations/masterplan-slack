// Anmeldung der KI-Assistenten (MCP) über GUARD, wie im DELEGATOR: /mcp ist eine geschützte Ressource
// (RFC 9728) und nennt GUARD als Anmeldeserver. Dort meldet sich die Person an, der Assistent bekommt ein
// Access-Token für die API-Resource MCP_RESOURCE und schickt es mit jeder Anfrage mit.
import { createRemoteJWKSet, jwtVerify, type JWTPayload } from 'jose';
import { sql } from 'drizzle-orm';
import * as env from '$app/env/private';
import { db, schema } from '#api/db/db.ts';
import { emailOfAccount } from '#api/services/accounts.ts';
import { providerMetadata } from '#api/services/auth.ts';

const { mcpConnections } = schema;

/** Ob der MCP-Server an ist. */
export const mcpEnabled = () => !!env.MCP_RESOURCE;

export async function protectedResourceMetadata() {
	return {
		resource: env.MCP_RESOURCE,
		authorization_servers: [(await providerMetadata()).issuer],
		bearer_methods_supported: ['header'],
		// Ohne diese Angabe fragen Assistenten nach allem, was GUARD kennt, und der lehnt das ab (invalid_scope).
		// Die E-Mail kommt aus `accounts`, offline_access bringt das Refresh-Token.
		scopes_supported: ['openid', 'offline_access'],
		resource_name: 'TMK-Bot'
	};
}

export interface McpPrincipal {
	email: string;
	clientId: string;
	clientName: string;
}

let keys: { uri: string; get: ReturnType<typeof createRemoteJWKSet> } | undefined;

async function verified(token: string): Promise<JWTPayload | null> {
	const { issuer, jwks_uri } = await providerMetadata();
	if (!jwks_uri) throw new Error('Der Login-Anbieter nennt keine Schlüssel (jwks_uri).');
	if (keys?.uri !== jwks_uri) keys = { uri: jwks_uri, get: createRemoteJWKSet(new URL(jwks_uri)) };
	return jwtVerify(token, keys.get, { issuer, audience: env.MCP_RESOURCE }).then(
		(r) => r.payload,
		() => null
	);
}

// Bis der Assistent beim Verbinden seinen Namen nennt: der Host aus seiner Client-ID (GUARD erlaubt
// Metadaten-Adressen als ID, z. B. https://claude.ai/…).
const nameFromId = (clientId: string) => URL.parse(clientId)?.hostname || 'KI-Assistent';

// Den Namen nennt ein Assistent nur bei `initialize`.
export function clientNameIn(body: unknown): string | null {
	for (const message of Array.isArray(body) ? body : [body]) {
		const m = message as { method?: unknown; params?: { clientInfo?: Record<string, unknown> } };
		if (m?.method !== 'initialize') continue;
		const { title, name } = m.params?.clientInfo ?? {};
		const text = [title, name].find((v) => typeof v === 'string' && v.trim()) as string | undefined;
		if (text) return text.trim().slice(0, 100);
	}
	return null;
}

export type McpCheck =
	{ principal: McpPrincipal } | { status: 401 } | { status: 403; message: string };

/**
 * Prüft das Bearer-Token einer Anfrage und schreibt die Verbindung (Person und Assistent) fort. Sie wird
 * bei jedem Aufruf nachgeschlagen, damit „Trennen“ sofort wirkt; ein getrennter Assistent bleibt draußen,
 * auch wenn GUARD ihm neue Tokens gibt, bis die Person ihn in TMK-Bot wieder zulässt.
 */
export async function checkMcpAccess(header: string | null, body: unknown): Promise<McpCheck> {
	const token = header?.match(/^Bearer\s+(.+)$/i)?.[1];
	const payload = token ? await verified(token) : null;
	if (!payload?.sub || !payload.exp) return { status: 401 };
	// Ein Token, mit dem jemand als andere Person handelt
	if (payload.act) return { status: 403, message: 'Impersonated accounts cannot use AI access.' };
	const email = await emailOfAccount(payload.sub);
	if (!email)
		return {
			status: 403,
			message: 'TMK-Bot does not know this account yet. Sign in to TMK-Bot in the browser once.'
		};
	const clientId = String(payload.client_id ?? payload.azp ?? 'unbekannt').slice(0, 500);
	const name = clientNameIn(body);
	const [row] = await db
		.insert(mcpConnections)
		.values({ email, clientId, name: name ?? nameFromId(clientId) })
		.onConflictDoUpdate({
			target: [mcpConnections.email, mcpConnections.clientId],
			set: {
				name: name ?? sql`${mcpConnections.name}`,
				// Abgewiesene Versuche zählen nicht als Nutzung
				lastUsedAt: sql`case when ${mcpConnections.blocked} then ${mcpConnections.lastUsedAt} else now() end`
			}
		})
		.returning();
	if (row.blocked)
		return {
			status: 403,
			message:
				'The user disconnected this assistant. They can allow it again in TMK-Bot (KI-Zugang).'
		};
	return { principal: { email, clientId, clientName: row.name } };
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
