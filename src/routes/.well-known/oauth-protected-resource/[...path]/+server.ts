import { error } from '@sveltejs/kit';
import { CORS, mcpEnabled, protectedResourceMetadata } from '#api/mcp/auth.ts';
import type { RequestHandler } from './$types';

// RFC 9728: wo sich ein KI-Assistent für /mcp anmeldet. Clients fragen mit Pfad (/mcp) oder ohne.
export const GET: RequestHandler = async ({ params }) => {
	if (!mcpEnabled() || !['', 'mcp'].includes(params.path)) error(404, 'Not found');
	return Response.json(await protectedResourceMetadata(), { headers: CORS });
};
export const OPTIONS: RequestHandler = () => new Response(null, { status: 204, headers: CORS });
