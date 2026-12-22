import { createMcpHandler } from '@modelcontextprotocol/server';
import { error, type RequestEvent } from '@sveltejs/kit';
import { loadAccess } from '#api/services/access.ts';
import { cors, CORS, mcpEnabled, verifyAccess } from '#api/mcp/oauth.ts';
import { createMcpServer } from '#api/mcp/server.ts';
import type { RequestHandler } from './$types';

// Der MCP-Endpunkt (Streamable HTTP, zustandslos). Ohne gültiges Token antwortet er mit 401 und nennt
// die Metadaten, über die ein Client die Anmeldung findet.
async function serve(event: RequestEvent) {
	if (!mcpEnabled()) error(404, 'Not found');
	const origin = event.url.origin;
	const principal = await verifyAccess(event.request.headers.get('authorization'), origin);
	if (!principal) {
		return new Response(
			JSON.stringify({ error: 'invalid_token', error_description: 'Sign in to TMK-Bot first.' }),
			{
				status: 401,
				headers: {
					'content-type': 'application/json',
					'WWW-Authenticate': `Bearer error="invalid_token", resource_metadata="${origin}/.well-known/oauth-protected-resource/mcp"`,
					...CORS
				}
			}
		);
	}
	const access = await loadAccess(principal.email);
	const handler = createMcpHandler(() => createMcpServer({ event, principal, access }), {
		responseMode: 'json'
	});
	return cors(await handler.fetch(event.request));
}

export const POST: RequestHandler = serve;
export const GET: RequestHandler = serve;
export const DELETE: RequestHandler = serve;
export const OPTIONS: RequestHandler = () =>
	mcpEnabled() ? new Response(null, { status: 204, headers: CORS }) : error(404, 'Not found');
