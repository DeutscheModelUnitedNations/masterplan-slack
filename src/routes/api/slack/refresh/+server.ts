import { json } from '@sveltejs/kit';
import { requireSomewhere } from '$lib/server/auth';
import { refreshSlackData } from '$lib/server/slack';

export async function POST({ locals }) {
	requireSomewhere(locals, 'slack.send_test');
	const status = await refreshSlackData();
	return json({ status });
}
