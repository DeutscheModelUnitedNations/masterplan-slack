import { startSignIn } from '#api/services/auth.ts';

// Ohne Fehler direkt weiter zum Login-Anbieter; mit Fehler zeigt die Seite, was schiefging.
export async function load(event) {
	const fehler = event.url.searchParams.get('fehler') ?? event.url.searchParams.get('error');
	if (!fehler) await startSignIn(event, event.url.searchParams.get('returnTo') ?? '/');
	return { fehler };
}
