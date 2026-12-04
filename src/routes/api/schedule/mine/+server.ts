import { json } from '@sveltejs/kit';
import { findPeopleForEmail } from '$api/services/people';
import { getPersonalSchedule } from '$api/services/schedule';

// Bewusst ohne Berechtigung: jede:r Eingeloggte sieht die eigenen Zeitpläne, aber wirklich nur die
// eigenen - aus allen Veranstaltungen, in deren Jahrgang eine Person mit genau der Login-E-Mail
// steht (siehe findPeopleForEmail). ?eventId wählt eine davon, alles andere wird ignoriert.
export async function GET({ locals, url }) {
	const empty = { match: null, events: [], days: [] };
	if (!locals.email) return json(empty);

	const entries = await findPeopleForEmail(locals.email);
	if (entries.length === 0) return json(empty);

	const requested = Number(url.searchParams.get('eventId'));
	const entry = entries.find((e) => e.event.id === requested) ?? entries[0];
	return json({
		match: { name: entry.person.name, eventId: entry.event.id },
		events: entries.map((e) => e.event),
		days: await getPersonalSchedule(entry.person.id, entry.event.id)
	});
}
