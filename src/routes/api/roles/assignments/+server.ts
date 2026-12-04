import { json } from '@sveltejs/kit';
import { idParam } from '$api/services/guard';
import { createAssignment } from '$api/services/roles';

// Berechtigung (roles.manage im Geltungsbereich, nur eigene Rechte weitergeben) prüft createAssignment.
// editionId: Jahrgang, null = alle Veranstaltungen.
export async function POST({ request, locals }) {
	const { email, roleId, editionId } = await request.json();
	const assignment = await createAssignment(locals.access, email, idParam(roleId, 'roleId'), editionId == null || editionId === '' ? null : idParam(editionId, 'editionId'));
	return json({ assignment });
}
