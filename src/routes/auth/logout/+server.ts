import { redirect } from '@sveltejs/kit';
import { logoutUrl } from '$lib/server/oidc';

export async function GET({ url, cookies }) {
	redirect(303, await logoutUrl(url, cookies));
}
