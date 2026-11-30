import { json } from '@sveltejs/kit';
import { requireSomewhere } from '$lib/server/auth';
import { getUsers } from '$lib/server/slack';

export async function GET({ locals }) {
	requireSomewhere(locals, 'slack.send_test');
	const users = await getUsers();
	return json({ users });
}
