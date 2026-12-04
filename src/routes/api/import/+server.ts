import { json } from '@sveltejs/kit';
import type { ImportPayload } from '$lib/import';
import { idParam, requirePermission } from '$api/services/guard';
import { importIntoEvent } from '$api/services/spreadsheet';

export async function POST({ request, locals }) {
	const body = (await request.json()) as { eventId: number; payload: ImportPayload };
	const eventId = idParam(body.eventId, 'eventId');
	requirePermission(locals.access, 'data.import', eventId);
	return json({ summary: await importIntoEvent(eventId, body.payload) });
}
