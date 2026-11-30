import { redirect } from '@sveltejs/kit';
import { loginUrl } from '$lib/server/oidc';

export async function GET({ url, cookies }) {
	redirect(303, await loginUrl(url, cookies));
}
