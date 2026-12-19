import { error } from '@sveltejs/kit';
import { authorizationServerMetadata, CORS, mcpEnabled, oauthJson } from '$api/mcp/oauth';
import type { RequestHandler } from './$types';

// RFC 8414: die Endpunkte des OAuth-Servers (siehe $api/mcp/oauth).
export const GET: RequestHandler = ({ params, url }) => {
	if (!mcpEnabled() || params.path !== '') error(404, 'Not found');
	return oauthJson(authorizationServerMetadata(url.origin));
};
export const OPTIONS: RequestHandler = () => new Response(null, { status: 204, headers: CORS });
