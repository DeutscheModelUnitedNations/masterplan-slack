import { json } from '@sveltejs/kit';
import { requireAdmin } from '$lib/server/auth';
import { getStatus } from '$lib/server/slack';

export async function GET({ locals }) {
	requireAdmin(locals);
	const status = await getStatus();
	return json({ status });
}
