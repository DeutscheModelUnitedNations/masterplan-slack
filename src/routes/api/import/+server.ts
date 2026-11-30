import { json } from '@sveltejs/kit';
import { conferenceIdParam, requirePermission } from '$lib/server/auth';
import { importIntoConference } from '$lib/server/spreadsheet';
import type { ImportPayload } from '$lib/import';

export async function POST({ request, locals }) {
	const body = (await request.json()) as { conferenceId: number; payload: ImportPayload };
	const conferenceId = conferenceIdParam(body.conferenceId);
	requirePermission(locals, 'data.import', conferenceId);
	return json({ summary: await importIntoConference(conferenceId, body.payload) });
}
