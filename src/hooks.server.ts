import { json, redirect, type Handle } from '@sveltejs/kit';
import { emailFromRequest } from '$lib/server/auth';
import { oidcEnabled, sessionEmail } from '$lib/server/oidc';
import { loadAccess } from '$lib/server/roles';

export const handle: Handle = async ({ event, resolve }) => {
	const { pathname, search } = event.url;
	// Mit OIDC: E-Mail aus der eigenen Session, sonst zum Login. Ohne: aus dem Header der Middleware.
	const email = oidcEnabled() ? sessionEmail(event.cookies) : emailFromRequest(event.request);

	if (oidcEnabled() && !email && !pathname.startsWith('/auth/')) {
		if (pathname.startsWith('/api/')) return json({ message: 'Nicht angemeldet.' }, { status: 401 });
		redirect(303, `/auth/login?returnTo=${encodeURIComponent(pathname + search)}`);
	}

	event.locals.email = email;
	event.locals.access = await loadAccess(email);
	return resolve(event);
};
