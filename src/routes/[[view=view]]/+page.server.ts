import { canSomewhere } from '$lib/permissions';
import { oidcEnabled } from '$lib/server/oidc';
import { googleServiceAccount } from '$lib/server/spreadsheet';
import type { PageServerLoad } from './$types';

export const load: PageServerLoad = async ({ locals }) => {
	return {
		email: locals.email,
		access: locals.access,
		// Abmelden gibt es nur mit eigenem OIDC-Login; beim Header-Login macht das die Middleware.
		canLogout: oidcEnabled(),
		googleAccount: canSomewhere(locals.access, 'data.import') ? googleServiceAccount() : null
	};
};
