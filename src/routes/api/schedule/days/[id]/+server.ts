import { error, json } from '@sveltejs/kit';
import { requireOn } from '$lib/server/auth';
import { deleteDay, updateDay } from '$lib/server/schedule';

export async function PATCH({ params, request, locals }) {
	const id = Number(params.id);
	await requireOn(locals, 'schedule.edit', 'day', id);
	const { label, date } = (await request.json()) as { label: string; date: string | null };
	if (!label?.trim()) error(400, 'Bezeichnung fehlt.');
	await updateDay(id, label.trim(), date);
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	const id = Number(params.id);
	await requireOn(locals, 'schedule.edit', 'day', id);
	await deleteDay(id);
	return json({ ok: true });
}
