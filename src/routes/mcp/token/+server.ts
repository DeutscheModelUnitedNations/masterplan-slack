import { error } from '@sveltejs/kit';
import { CORS, exchange, mcpEnabled, OAuthFailure, oauthJson } from '#api/mcp/oauth.ts';
import type { RequestHandler } from './$types';

// Code bzw. Refresh-Token gegen Tokens (formularcodiert, wie OAuth es vorsieht).
export const POST: RequestHandler = async ({ request, url }) => {
	if (!mcpEnabled()) error(404, 'Not found');
	try {
		return oauthJson(await exchange(new URLSearchParams(await request.text()), url.origin));
	} catch (e) {
		if (e instanceof OAuthFailure)
			return oauthJson({ error: e.code, error_description: e.message }, e.status);
		throw e;
	}
};
export const OPTIONS: RequestHandler = () => new Response(null, { status: 204, headers: CORS });
