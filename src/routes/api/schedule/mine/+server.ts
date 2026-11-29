import { json } from '@sveltejs/kit';
import { findPeopleForEmail, getPersonalSchedule } from '$lib/server/schedule';

// Kein requireAdmin() hier bewusst - jeder eingeloggte Nutzer darf seine
// eigenen Zeitplaene sehen, aber wirklich nur seine eigenen: aus allen
// Konferenzen, in denen eine Person mit genau seiner Login-E-Mail hinterlegt ist
// (siehe findPeopleForEmail). ?conferenceId waehlt eine davon, alles andere wird ignoriert.
export async function GET({ locals, url }) {
	if (!locals.email) return json({ match: null, conferences: [], days: [] });

	const entries = await findPeopleForEmail(locals.email);
	if (entries.length === 0) return json({ match: null, conferences: [], days: [] });

	const requested = Number(url.searchParams.get('conferenceId'));
	const entry = entries.find((e) => e.conference.id === requested) ?? entries[0];
	const days = await getPersonalSchedule(entry.person.id, entry.person.conferenceId);

	return json({
		match: { name: entry.person.name, conferenceId: entry.conference.id, conferenceName: entry.conference.name },
		conferences: entries.map((e) => e.conference),
		days
	});
}
