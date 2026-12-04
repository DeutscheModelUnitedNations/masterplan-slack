import { json } from '@sveltejs/kit';
import { idParam } from '$api/services/guard';
import { deleteAssignment } from '$api/services/roles';

export async function DELETE({ params, locals }) {
	await deleteAssignment(locals.access, idParam(params.id));
	return json({ ok: true });
}
