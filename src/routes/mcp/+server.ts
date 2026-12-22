import { createMcpHandler } from '@modelcontextprotocol/server';
import { error, type RequestEvent } from '@sveltejs/kit';
import { loadAccess } from '#api/services/access.ts';
import { checkMcpAccess, cors, CORS, mcpEnabled } from '#api/mcp/auth.ts';
import { createMcpServer } from '#api/mcp/server.ts';
import type { RequestHandler } from './$types';

// Der MCP-Endpunkt (Streamable HTTP, zustandslos). Ohne gültiges Token antwortet er mit 401 und nennt
// die Metadaten, über die ein Client die Anmeldung findet.
async function serve(event: RequestEvent) {
	if (!mcpEnabled()) error(404, 'Not found');
	const { request, url } = event;
	const body =
		request.method === 'POST'
			? await request
					.clone()
					.json()
					.catch(() => null)
			: null;
	const result = await checkMcpAccess(request.headers.get('authorization'), body);
	if (!('principal' in result)) {
		const unknown = result.status === 401;
		return Response.json(
			{
				error: unknown ? 'invalid_token' : 'access_denied',
				error_description: unknown ? 'Sign in first.' : result.message
			},
			{
				status: result.status,
				headers: {
					...(unknown && {
						'WWW-Authenticate': `Bearer error="invalid_token", resource_metadata="${url.origin}/.well-known/oauth-protected-resource/mcp"`
					}),
					...CORS
				}
			}
		);
	}
	const { principal } = result;
	const access = await loadAccess(principal.email);
	const handler = createMcpHandler(() => createMcpServer({ event, principal, access }), {
		responseMode: 'json'
	});
	return cors(await handler.fetch(request));
}

export const POST: RequestHandler = serve;
export const GET: RequestHandler = serve;
export const DELETE: RequestHandler = serve;
export const OPTIONS: RequestHandler = () =>
	mcpEnabled() ? new Response(null, { status: 204, headers: CORS }) : error(404, 'Not found');
