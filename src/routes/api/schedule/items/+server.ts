import { error, json } from '@sveltejs/kit';
import { requireOn, requireSameConference } from '$lib/server/auth';
import { createItem, createItemOnDays, listItems } from '$lib/server/schedule';

export async function GET({ url, locals }) {
	const dayId = Number(url.searchParams.get('dayId'));
	if (!dayId) error(400, 'dayId fehlt.');
	await requireOn(locals, 'schedule.read', 'day', dayId);
	return json({ items: await listItems(dayId) });
}

export async function POST({ request, locals }) {
	const body = (await request.json()) as {
		dayId: number;
		time: string;
		endTime: string | null;
		title: string;
		locationId: number | null;
		teamInfo: boolean;
		// Zusaetzliche Tage, auf denen derselbe Programmpunkt wiederkehrend angelegt wird.
		repeatOnDayIds?: number[];
	};
	const { repeatOnDayIds, ...input } = body;
	const conferenceId = await requireOn(locals, 'schedule.edit', 'day', body.dayId);
	if (input.locationId) await requireSameConference('location', input.locationId, conferenceId);
	const extraDayIds = (repeatOnDayIds ?? []).filter((dayId) => dayId !== body.dayId);
	for (const dayId of extraDayIds) await requireSameConference('day', dayId, conferenceId);

	const id = await createItem(input);
	const repeatedIds = extraDayIds.length > 0 ? await createItemOnDays(extraDayIds, input) : [];
	return json({ id, repeatedIds });
}
