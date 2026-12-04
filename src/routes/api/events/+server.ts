import { json } from '@sveltejs/kit';
import { canSeeEvent } from '$lib/permissions';
import { requirePermission } from '$api/services/guard';
import { createEvent, listEvents, parseEventFields } from '$api/services/events';

// Jede:r sieht nur die Veranstaltungen, für die er/sie irgendeine Berechtigung hat.
export async function GET({ locals }) {
	const events = (await listEvents()).filter((e) => canSeeEvent(locals.access, e.id));
	return json({ events });
}

// Anlegen braucht events.manage für alle Veranstaltungen - die neue gibt es ja noch nicht.
export async function POST({ request, locals }) {
	requirePermission(locals.access, 'events.manage');
	return json({ event: await createEvent(parseEventFields(await request.json())) });
}
