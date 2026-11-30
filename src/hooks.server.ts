import type { Handle } from '@sveltejs/kit';
import { emailFromRequest } from '$lib/server/auth';
import { loadAccess } from '$lib/server/roles';

export const handle: Handle = async ({ event, resolve }) => {
	const email = emailFromRequest(event.request);
	event.locals.email = email;
	event.locals.access = await loadAccess(email);
	return resolve(event);
};
