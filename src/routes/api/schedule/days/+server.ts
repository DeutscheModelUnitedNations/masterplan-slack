import { error, json } from '@sveltejs/kit';
import { requireAdmin } from '$lib/server/auth';
import { createDay, listDays } from '$lib/server/schedule';

export async function GET({ url, locals }) {
	requireAdmin(locals);
	const conferenceId = Number(url.searchParams.get('conferenceId'));
	if (!conferenceId) error(400, 'conferenceId fehlt.');
	return json({ days: await listDays(conferenceId) });
}

export async function POST({ request, locals }) {
	requireAdmin(locals);
	const { conferenceId, label, date } = (await request.json()) as {
		conferenceId: number;
		label: string;
		date?: string | null;
	};
	const day = await createDay(conferenceId, label.trim(), date ?? null);
	return json({ day });
}
