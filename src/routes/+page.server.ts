import { googleServiceAccount } from '$lib/server/spreadsheet';
import type { PageServerLoad } from './$types';

export const load: PageServerLoad = async ({ locals }) => {
	return {
		email: locals.email,
		isAdmin: locals.isAdmin,
		googleAccount: locals.isAdmin ? googleServiceAccount() : null
	};
};
