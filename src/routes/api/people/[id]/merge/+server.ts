import { error, json } from '@sveltejs/kit';
import { requireOn, requireSameConference } from '$lib/server/auth';
import { mergePerson } from '$lib/server/schedule';

// Person [id] in intoId überführen und löschen (siehe mergePerson).
export async function POST({ request, params, locals }) {
	const id = Number(params.id);
	const conferenceId = await requireOn(locals, 'people.edit', 'person', id);
	const { intoId } = (await request.json()) as { intoId: number };
	if (!intoId || intoId === id) error(400, 'Bitte eine andere Person als Ziel wählen.');
	await requireSameConference('person', intoId, conferenceId);
	await mergePerson(id, intoId);
	return json({ ok: true });
}
