import { json } from '@sveltejs/kit';
import { createAssignment } from '$lib/server/roles';

// Berechtigung (roles.manage im Geltungsbereich, nur eigene Rechte weitergeben) prüft createAssignment.
export async function POST({ request, locals }) {
	// pool: Marke + Jahrgang (z.B. "munbw-2027"), null/leer = alle Veranstaltungen.
	const { email, roleId, pool } = (await request.json()) as { email: string; roleId: number; pool: string | null };
	const assignment = await createAssignment(locals.access, email, Number(roleId), pool);
	return json({ assignment });
}
