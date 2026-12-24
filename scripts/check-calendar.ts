// Selbsttest für das Kalender-Abo: bun scripts/check-calendar.ts
import assert from 'node:assert/strict';
import { toIcs } from '../src/lib/calendar';

const base = {
	timeNote: null,
	info: false,
	chore: false,
	needed: null,
	location: null,
	locationLabel: null,
	fromLocationId: null,
	vehicle: null
};
const ics = toIcs(
	'TMK-Bot: Test',
	[
		{ date: null, items: [{ ...base, id: 9, time: '10:00', endTime: null, title: 'ohne Datum' }] },
		{
			date: '2091-03-13',
			items: [
				{
					...base,
					id: 1,
					time: '23:30',
					endTime: '00:30',
					title: 'Party; laut, lang',
					locationLabel: 'Haus › Saal',
					location: {
						id: 1,
						eventId: 1,
						name: 'Saal',
						scope: 'event',
						lat: null,
						lng: null,
						address: 'Weg 1, Kiel',
						parentId: null
					}
				},
				{ ...base, id: 2, time: null, endTime: null, title: 'Ganzer Tag', timeNote: 'danach' },
				{
					...base,
					id: 3,
					time: '08:00',
					endTime: '08:20',
					title: 'Transfer',
					fromLocationId: 1,
					locationLabel: 'Hotel → Landtag',
					vehicle: { id: 1, eventId: 1, name: 'Bus', seats: 8, plate: 'KI-X 1' }
				},
				{ ...base, id: 4, time: '09:00', endTime: null, title: 'Ä'.repeat(60) }
			]
		}
	],
	new Date('2091-01-01T12:00:00Z')
);
const lines = ics.split('\r\n');
assert.ok(lines.includes('LOCATION:Haus › Saal\\, Weg 1\\, Kiel'), 'Raum und Adresse');
assert.ok(!ics.includes('ohne Datum'), 'ohne Datum nicht im Kalender');
assert.ok(
	lines.includes('DTSTART;TZID=Europe/Berlin:20910313T233000') &&
		lines.includes('DTEND;TZID=Europe/Berlin:20910314T003000'),
	'über Mitternacht'
);
assert.ok(lines.includes('SUMMARY:Party\\; laut\\, lang'));
assert.ok(
	lines.includes('DTSTART;VALUE=DATE:20910313') &&
		lines.includes('DTEND;VALUE=DATE:20910314') &&
		lines.includes('DESCRIPTION:danach')
);
assert.ok(
	lines.includes('SUMMARY:Shuttle Hotel → Landtag: Transfer') &&
		lines.includes('DESCRIPTION:Fahrzeug: Bus (KI-X 1)')
);
assert.ok(
	lines.every((l) => new TextEncoder().encode(l).length <= 75),
	'Zeilen höchstens 75 Bytes'
);
assert.ok(ics.includes('\r\n Ä'), 'umgebrochen');
assert.equal((ics.match(/BEGIN:VEVENT/g) ?? []).length, 4);
console.log('calendar ok');
