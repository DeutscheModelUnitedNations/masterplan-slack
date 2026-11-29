import { json } from '@sveltejs/kit';
import { requireAdmin } from '$lib/server/auth';
import { deleteConference, parseConferenceFields, updateConference } from '$lib/server/schedule';

export async function PATCH({ request, params, locals }) {
	requireAdmin(locals);
	await updateConference(Number(params.id), parseConferenceFields(await request.json()));
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	requireAdmin(locals);
	await deleteConference(Number(params.id));
	return json({ ok: true });
}
