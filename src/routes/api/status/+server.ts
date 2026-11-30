import { json } from '@sveltejs/kit';
import { requireSomewhere } from '$lib/server/auth';
import { getStatus } from '$lib/server/slack';

export async function GET({ locals }) {
	requireSomewhere(locals, 'slack.send_test');
	const status = await getStatus();
	return json({ status });
}
