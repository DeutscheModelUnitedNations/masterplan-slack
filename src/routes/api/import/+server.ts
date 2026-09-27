import { error, json } from '@sveltejs/kit';
import { requireAdmin } from '$lib/server/auth';
import { importIntoConference } from '$lib/server/spreadsheet';
import type { ImportPayload } from '$lib/import';

export async function POST({ request, locals }) {
	requireAdmin(locals);
	const { conferenceId, payload } = (await request.json()) as { conferenceId: number; payload: ImportPayload };
	if (!conferenceId) error(400, 'conferenceId fehlt.');
	return json({ summary: await importIntoConference(conferenceId, payload) });
}
