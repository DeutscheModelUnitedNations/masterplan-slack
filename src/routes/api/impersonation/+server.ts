import { endImpersonation } from '#api/services/auth.ts';
import { idParam } from '#api/services/guard.ts';
import { startImpersonation } from '#api/services/impersonation.ts';

// Als andere Person anmelden: { personId }. Beenden: DELETE. Danach lädt die Seite ganz neu.
export async function POST(event) {
	const { personId } = await event.request.json().catch(() => ({}));
	await startImpersonation(event, idParam(personId, 'personId'));
	return new Response(null, { status: 204 });
}

export async function DELETE(event) {
	const { impersonator, email } = event.locals;
	await endImpersonation(event);
	if (impersonator) console.info(`Impersonation ended: ${impersonator} als ${email}`);
	return new Response(null, { status: 204 });
}
