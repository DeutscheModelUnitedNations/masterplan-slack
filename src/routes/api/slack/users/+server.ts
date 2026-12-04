import { json } from '@sveltejs/kit';
import { requireSomewhere } from '$api/services/guard';
import { getUsers } from '$api/services/slack';
import { workspaceParam } from '$api/services/slackParams';

export async function GET({ url, locals }) {
	requireSomewhere(locals.access, 'slack.send_test');
	return json({ users: await getUsers(workspaceParam(url.searchParams.get('workspace')) ?? 'DMUN') });
}
