import { json } from '@sveltejs/kit';
import { requireSomewhere } from '$api/services/guard';
import { refreshSlackData } from '$api/services/slack';
import { workspaceParam } from '$api/services/slackParams';

export async function POST({ request, locals }) {
	requireSomewhere(locals.access, 'slack.send_test');
	const ws = workspaceParam((await request.json()).workspace) ?? 'DMUN';
	return json({ status: await refreshSlackData(ws) });
}
