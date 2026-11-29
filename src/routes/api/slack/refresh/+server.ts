import { json } from '@sveltejs/kit';
import { requireAdmin } from '$lib/server/auth';
import { refreshSlackData } from '$lib/server/slack';

export async function POST({ locals }) {
	requireAdmin(locals);
	const status = await refreshSlackData();
	return json({ status });
}
