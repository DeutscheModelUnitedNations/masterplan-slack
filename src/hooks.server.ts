import { json, redirect, type Handle } from '@sveltejs/kit';
import { sequence } from '@sveltejs/kit/hooks';
import { authHandle, sessionEmail } from '$api/services/auth';
import { loadAccess } from '$api/services/access';

// Alles außer der Anmeldung selbst verlangt eine Sitzung. Danach die Rechte einmal pro Request laden.
const app: Handle = async ({ event, resolve }) => {
	const { pathname, search } = event.url;
	const email = await sessionEmail(event);
	const open = pathname.startsWith('/auth/') || pathname === '/login' || pathname === '/logout';

	if (!email && !open) {
		if (pathname.startsWith('/api/')) return json({ message: 'Nicht angemeldet.' }, { status: 401 });
		redirect(303, `/login?returnTo=${encodeURIComponent(pathname + search)}`);
	}

	event.locals.email = email;
	event.locals.access = await loadAccess(email);
	return resolve(event);
};

export const handle = sequence(authHandle, app);
