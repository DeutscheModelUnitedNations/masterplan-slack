import { json } from '@sveltejs/kit';
import { idParam, requireOn, requireSameEvent } from '$api/services/guard';
import { mergePerson } from '$api/services/people';

// Person [id] in intoId überführen und löschen (siehe mergePerson).
export async function POST({ request, params, locals }) {
	const id = idParam(params.id);
	const eventId = await requireOn(locals.access, 'people.edit', 'person', id);
	const intoId = idParam((await request.json()).intoId, 'intoId');
	await requireSameEvent('person', intoId, eventId);
	await mergePerson(id, intoId);
	return json({ ok: true });
}
