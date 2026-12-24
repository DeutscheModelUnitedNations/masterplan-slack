// Kalender-Abo (iCalendar, RFC 5545) für „Mein Plan“. Bewusst sparsam: nur Titel, Zeit, Ort und Fahrzeug, keine
// Namen anderer Personen. Reine Funktion, geprüft in scripts/check-calendar.ts.
import { isShuttle } from './shuttles';
import { vehicleLabel, type ScheduleItem } from './types';

export interface CalendarDay {
	date: string | null;
	items: Pick<
		ScheduleItem,
		| 'id'
		| 'time'
		| 'endTime'
		| 'timeNote'
		| 'title'
		| 'info'
		| 'location'
		| 'locationLabel'
		| 'fromLocationId'
		| 'vehicle'
	>[];
}

// Ortszeit der Veranstaltungen
const TZ = [
	'BEGIN:VTIMEZONE',
	'TZID:Europe/Berlin',
	'BEGIN:DAYLIGHT',
	'TZOFFSETFROM:+0100',
	'TZOFFSETTO:+0200',
	'TZNAME:CEST',
	'DTSTART:19700329T020000',
	'RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=-1SU',
	'END:DAYLIGHT',
	'BEGIN:STANDARD',
	'TZOFFSETFROM:+0200',
	'TZOFFSETTO:+0100',
	'TZNAME:CET',
	'DTSTART:19701025T030000',
	'RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU',
	'END:STANDARD',
	'END:VTIMEZONE'
];

const esc = (s: string) =>
	s.replace(/\\/g, '\\\\').replace(/;/g, '\\;').replace(/,/g, '\\,').replace(/\r?\n/g, '\\n');
const ymd = (date: string) => date.replaceAll('-', '');
const nextDay = (date: string) =>
	new Date(Date.parse(`${date}T00:00:00Z`) + 86_400_000).toISOString().slice(0, 10);
const stamp = (date: string, time: string) => `${ymd(date)}T${time.replace(':', '')}00`;

// Zeilen höchstens 75 Bytes, Fortsetzung mit Leerzeichen; nie mitten in einem UTF-8-Zeichen.
function fold(line: string): string {
	const out: string[] = [];
	let cur = '';
	let bytes = 0;
	for (const ch of line) {
		const n = new TextEncoder().encode(ch).length;
		if (bytes + n > (out.length ? 74 : 75)) {
			out.push(cur);
			cur = '';
			bytes = 0;
		}
		cur += ch;
		bytes += n;
	}
	return [...out, cur].join('\r\n ');
}

export function toIcs(name: string, days: CalendarDay[], now = new Date()): string {
	const dtstamp = now.toISOString().replace(/[-:]/g, '').replace(/\.\d+/, '');
	const events = days.flatMap(({ date, items }) =>
		!date
			? []
			: items.map((i) => {
					const when = i.time
						? [
								`DTSTART;TZID=Europe/Berlin:${stamp(date, i.time)}`,
								...(i.endTime
									? [
											`DTEND;TZID=Europe/Berlin:${stamp(i.endTime < i.time ? nextDay(date) : date, i.endTime)}`
										]
									: [])
							]
						: [`DTSTART;VALUE=DATE:${ymd(date)}`, `DTEND;VALUE=DATE:${ymd(nextDay(date))}`];
					const trip = isShuttle(i);
					const summary = trip ? `Shuttle ${i.locationLabel ?? ''}: ${i.title}` : i.title;
					// Raum und Adresse: die Adresse allein führt nur bis zum Haus
					const place = trip
						? null
						: [i.locationLabel, i.location?.address].filter(Boolean).join(', ');
					const notes = [
						i.timeNote,
						trip && i.vehicle ? `Fahrzeug: ${vehicleLabel(i.vehicle)}` : null
					]
						.filter(Boolean)
						.join('\n');
					return [
						'BEGIN:VEVENT',
						`UID:item-${i.id}@tmk-bot`,
						`DTSTAMP:${dtstamp}`,
						...when,
						`SUMMARY:${esc(summary)}`,
						...(place ? [`LOCATION:${esc(place)}`] : []),
						...(notes ? [`DESCRIPTION:${esc(notes)}`] : []),
						...(i.info ? ['TRANSP:TRANSPARENT'] : []),
						'END:VEVENT'
					];
				})
	);
	const lines = [
		'BEGIN:VCALENDAR',
		'VERSION:2.0',
		'PRODID:-//TMK-Bot//Mein Plan//DE',
		'CALSCALE:GREGORIAN',
		`X-WR-CALNAME:${esc(name)}`,
		'X-WR-TIMEZONE:Europe/Berlin',
		'REFRESH-INTERVAL;VALUE=DURATION:PT1H',
		'X-PUBLISHED-TTL:PT1H',
		...TZ,
		...events.flat(),
		'END:VCALENDAR'
	];
	return lines.map(fold).join('\r\n') + '\r\n';
}
