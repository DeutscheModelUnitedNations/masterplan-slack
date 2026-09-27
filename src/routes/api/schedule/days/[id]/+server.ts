import { json } from '@sveltejs/kit';
import { requireAdmin } from '$lib/server/auth';
import { deleteDay, updateDay } from '$lib/server/schedule';

export async function PATCH({ params, request, locals }) {
	requireAdmin(locals);
	const { label, date } = (await request.json()) as { label: string; date: string | null };
	await updateDay(Number(params.id), label.trim(), date);
	return json({ ok: true });
}

export async function DELETE({ params, locals }) {
	requireAdmin(locals);
	await deleteDay(Number(params.id));
	return json({ ok: true });
}
