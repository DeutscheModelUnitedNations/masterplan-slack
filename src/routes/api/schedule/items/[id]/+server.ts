import { json } from '@sveltejs/kit';
import { requireOn, requireSameConference } from '$lib/server/auth';
import { deleteItem, updateItem } from '$lib/server/schedule';

export async function PATCH({ request, params, locals }) {
	const id = Number(params.id);
	const conferenceId = await requireOn(locals, 'schedule.edit', 'item', id);
	const body = (await request.json()) as {
		dayId: number;
		time: string;
		endTime: string | null;
		title: string;
		locationId: number | null;
		teamInfo: boolean;
	};
	await requireSameConference('day', body.dayId, conferenceId);
	if (body.locationId) await requireSameConference('location', body.locationId, conferenceId);
	await updateItem(id, body);
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	const id = Number(params.id);
	await requireOn(locals, 'schedule.edit', 'item', id);
	await deleteItem(id);
	return json({ ok: true });
}
