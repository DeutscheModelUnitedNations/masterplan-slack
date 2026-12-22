import { canSomewhere } from '#lib/permissions.ts';
import { impersonationConfigured } from '#api/services/impersonation.ts';
import { googleServiceAccount } from '#api/services/spreadsheet.ts';
import type { PageServerLoad } from './$types';

export const load: PageServerLoad = async ({ locals }) => {
	return {
		email: locals.email,
		access: locals.access,
		impersonated: !!locals.impersonator,
		canImpersonate: locals.access.globalAdmin && impersonationConfigured(),
		googleAccount:
			canSomewhere(locals.access, 'data.import') || canSomewhere(locals.access, 'data.export')
				? googleServiceAccount()
				: null
	};
};
