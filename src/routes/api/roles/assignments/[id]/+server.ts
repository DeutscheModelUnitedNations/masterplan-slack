import { json } from '@sveltejs/kit';
import { deleteAssignment } from '$lib/server/roles';

export async function DELETE({ params, locals }) {
	await deleteAssignment(locals.access, Number(params.id));
	return json({ ok: true });
}
