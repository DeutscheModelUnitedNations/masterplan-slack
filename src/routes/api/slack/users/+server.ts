import { json } from '@sveltejs/kit';
import { requireAdmin } from '$lib/server/auth';
import { getUsers } from '$lib/server/slack';

export async function GET({ locals }) {
	requireAdmin(locals);
	const users = await getUsers();
	return json({ users });
}
