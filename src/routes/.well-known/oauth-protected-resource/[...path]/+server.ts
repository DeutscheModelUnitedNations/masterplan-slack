import { error } from '@sveltejs/kit';
import { CORS, mcpEnabled, oauthJson, protectedResourceMetadata } from '#api/mcp/oauth';
import type { RequestHandler } from './$types';

// RFC 9728: wo sich ein KI-Assistent für /mcp anmeldet. Clients fragen mit Pfad (/mcp) oder ohne.
export const GET: RequestHandler = ({ params, url }) => {
	if (!mcpEnabled() || !['', 'mcp'].includes(params.path)) error(404, 'Not found');
	return oauthJson(protectedResourceMetadata(url.origin));
};
export const OPTIONS: RequestHandler = () => new Response(null, { status: 204, headers: CORS });
