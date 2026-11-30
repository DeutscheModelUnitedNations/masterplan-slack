import { json } from '@sveltejs/kit';
import { conferenceIdParam, requirePermission } from '$lib/server/auth';
import { deleteConference, parseConferenceFields, updateConference } from '$lib/server/schedule';

export async function PATCH({ request, params, locals }) {
	const id = conferenceIdParam(params.id);
	requirePermission(locals, 'conferences.manage', id);
	await updateConference(id, parseConferenceFields(await request.json()));
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	const id = conferenceIdParam(params.id);
	requirePermission(locals, 'conferences.manage', id);
	await deleteConference(id);
	return json({ ok: true });
}
