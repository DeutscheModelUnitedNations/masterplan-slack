import { json } from '@sveltejs/kit';
import { idParam, requireOn, requireSameEvent } from '$api/services/guard';
import { createItemOnDays, getDay, listItems } from '$api/services/schedule';

export async function GET({ url, locals }) {
	const dayId = idParam(url.searchParams.get('dayId'), 'dayId');
	await requireOn(locals.access, 'schedule.read', 'day', dayId);
	return json({ items: await listItems([dayId]) });
}

// repeatOnDayIds: zusätzliche Tage, auf denen derselbe Programmpunkt wiederkehrend angelegt wird.
export async function POST({ request, locals }) {
	const { dayId, repeatOnDayIds, ...input } = await request.json();
	const eventId = await requireOn(locals.access, 'schedule.edit', 'day', idParam(dayId, 'dayId'));
	if (input.locationId) await requireSameEvent('location', idParam(input.locationId, 'locationId'), eventId);
	const dayIds = [dayId, ...((repeatOnDayIds ?? []) as number[]).filter((d) => d !== dayId)];
	for (const d of dayIds) await requireSameEvent('day', idParam(d, 'dayId'), eventId);
	const [id, ...repeatedIds] = await createItemOnDays(await Promise.all(dayIds.map(getDay)), input);
	return json({ id, repeatedIds });
}
