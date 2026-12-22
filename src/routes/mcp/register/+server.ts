import { error } from '@sveltejs/kit';
import { CORS, mcpEnabled, OAuthFailure, oauthJson, registerClient } from '#api/mcp/oauth.ts';
import type { RequestHandler } from './$types';

// RFC 7591: KI-Assistenten registrieren sich hier selbst.
export const POST: RequestHandler = async ({ request }) => {
	if (!mcpEnabled()) error(404, 'Not found');
	try {
		return oauthJson(await registerClient(await request.json().catch(() => null)), 201);
	} catch (e) {
		if (e instanceof OAuthFailure)
			return oauthJson({ error: e.code, error_description: e.message }, e.status);
		throw e;
	}
};
export const OPTIONS: RequestHandler = () => new Response(null, { status: 204, headers: CORS });
