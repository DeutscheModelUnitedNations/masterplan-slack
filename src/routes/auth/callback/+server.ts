import { redirect } from '@sveltejs/kit';
import { finishLogin } from '$lib/server/oidc';

export async function GET({ url, cookies }) {
	redirect(303, await finishLogin(url, cookies));
}
