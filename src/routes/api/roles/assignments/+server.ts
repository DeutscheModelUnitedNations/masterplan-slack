import { json } from '@sveltejs/kit';
import { createAssignment } from '$lib/server/roles';

// Berechtigung (roles.manage im Geltungsbereich, nur eigene Rechte weitergeben) prüft createAssignment.
export async function POST({ request, locals }) {
	const { email, roleId, conferenceId } = (await request.json()) as {
		email: string;
		roleId: number;
		conferenceId: number | null;
	};
	const assignment = await createAssignment(locals.access, email, Number(roleId), conferenceId ? Number(conferenceId) : null);
	return json({ assignment });
}
