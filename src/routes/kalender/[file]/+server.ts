// Kalender-Abo zu „Mein Plan“ (services/calendar.ts). Ohne Login: der geheime Link ist der Zugang.
import { error } from '@sveltejs/kit';
import { calendarFeed } from '#api/services/calendar.ts';

export async function GET({ params }) {
	const ics = params.file.endsWith('.ics') ? await calendarFeed(params.file.slice(0, -4)) : null;
	// Ungültig, abgelaufen oder ersetzt: immer dieselbe Antwort, damit sich nichts erraten lässt.
	if (!ics) error(404, 'Diesen Kalender gibt es nicht (mehr).');
	return new Response(ics, {
		headers: {
			'content-type': 'text/calendar; charset=utf-8',
			'cache-control': 'private, no-store',
			'x-robots-tag': 'noindex',
			'referrer-policy': 'no-referrer'
		}
	});
}
