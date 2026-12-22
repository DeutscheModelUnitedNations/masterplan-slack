import { error, redirect } from '@sveltejs/kit';
import { editionLabel } from '#lib/types.ts';
import { checkAuthorize, errorRedirect, issueCode, mcpEnabled } from '#api/mcp/oauth.ts';
import { usableEvents } from '#api/mcp/server.ts';
import type { Actions, PageServerLoad } from './$types';

// Zustimmung zu einem KI-Assistenten. Zurück geht es zur Adresse des Assistenten, geprüft bei der Registrierung.
// Die Sitzung verlangt schon hooks.server.ts (sonst Login mit returnTo).
async function check(url: URL) {
	if (!mcpEnabled()) error(404, 'Not found');
	const checked = await checkAuthorize(url.searchParams, url.origin);
	if ('redirect' in checked) redirect(303, checked.redirect, { external: true });
	return checked;
}

export const load: PageServerLoad = async ({ url, locals }) => {
	const checked = await check(url);
	if ('fatal' in checked) return { fatal: checked.fatal };
	const editions = new Map<number, { label: string; project: string }>();
	for (const e of await usableEvents(locals.access))
		editions.set(e.editionId, { label: editionLabel(e), project: e.project });
	return {
		client: checked.client.name,
		returnHost: new URL(checked.request.redirectUri).host || checked.request.redirectUri,
		email: locals.email,
		editions: [...editions.values()]
	};
};

export const actions: Actions = {
	default: async ({ url, request, locals }) => {
		const checked = await check(url);
		if ('fatal' in checked) error(400, checked.fatal);
		const { request: auth } = checked;
		const allow = (await request.formData()).get('decision') === 'allow';
		if (!allow || !locals.email || (await usableEvents(locals.access)).length === 0)
			redirect(
				303,
				errorRedirect(
					auth.redirectUri,
					auth.state,
					'access_denied',
					'The user did not connect the assistant.'
				),
				{ external: true }
			);
		redirect(303, issueCode(auth, locals.email), { external: true });
	}
};
