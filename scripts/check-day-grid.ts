// Selbsttest für den Kalender (#lib/dayGrid): bun scripts/check-day-grid.ts
import assert from 'node:assert/strict';
import {
	colorizer,
	dragSpan,
	drawSpan,
	freeTogether,
	hourRange,
	strength
} from '../src/lib/dayGrid';
import { indexLocations } from '../src/lib/locations';
import type { Group, Location, ScheduleItem } from '../src/lib/types';

const h = (t: string) => Number(t.slice(0, 2)) * 60 + Number(t.slice(3));
const span = (a: string, b: string | null) => ({ start: h(a), end: b ? h(b) : null });

// Verschieben: rastet auf 15 Minuten, die Länge bleibt genau gleich
assert.deepEqual(dragSpan(span('09:00', '10:00'), 'move', 20), span('09:15', '10:15'));
assert.deepEqual(dragSpan(span('09:20', '10:10'), 'move', 30), span('09:45', '10:35'));
assert.deepEqual(dragSpan(span('09:00', null), 'move', -60), span('08:00', null));
// Grenzen bei 0 und 24 Uhr
assert.deepEqual(dragSpan(span('01:00', '02:00'), 'move', -500), span('00:00', '01:00'));
assert.deepEqual(dragSpan(span('22:00', '23:00'), 'move', 500), span('23:00', '24:00'));
assert.deepEqual(dragSpan(span('22:00', null), 'move', 500), span('23:45', null));
// Schon über Mitternacht: bleibt erlaubt, der Beginn bleibt im Tag
assert.deepEqual(dragSpan(span('23:30', '24:30'), 'move', 60), span('23:45', '24:45'));
// Rand ziehen: mindestens 15 Minuten
assert.deepEqual(dragSpan(span('09:00', '10:00'), 'end', 31), span('09:00', '10:30'));
// Aufziehen: nach unten wie nach oben, mindestens eine Viertelstunde, nicht aus dem Tag hinaus
assert.deepEqual(drawSpan(550, 625), span('09:00', '10:30'));
assert.deepEqual(drawSpan(625, 550), span('09:00', '10:30'));
assert.deepEqual(drawSpan(540, 540), span('09:00', '09:15'));
assert.deepEqual(drawSpan(1430, 1600), span('23:45', '24:00'));
assert.deepEqual(drawSpan(30, -80), span('00:00', '00:30'));
assert.deepEqual(dragSpan(span('09:00', '10:00'), 'end', -300), span('09:00', '09:15'));
assert.deepEqual(dragSpan(span('09:20', '10:00'), 'end', -300), span('09:20', '09:45'));
assert.deepEqual(dragSpan(span('23:00', '23:30'), 'end', 300), span('23:00', '24:00'));
assert.deepEqual(dragSpan(span('09:00', null), 'end', 30), span('09:00', '10:00'));
assert.deepEqual(dragSpan(span('09:00', '10:00'), 'start', 300), span('09:45', '10:00'));
assert.deepEqual(dragSpan(span('01:00', '02:00'), 'start', -300), span('00:00', '02:00'));
// Endet nach Mitternacht: der Beginn bleibt trotzdem am Tag
assert.deepEqual(dragSpan(span('23:00', '25:00'), 'start', 120), span('23:45', '25:00'));
// Ohne Endzeit: oben ziehen hält das gezeichnete Ende (30 Minuten) fest
assert.deepEqual(dragSpan(span('09:00', null), 'start', -60), span('08:00', '09:30'));

const item = (time: string | null, endTime: string | null, personIds: number[], o = {}) =>
	({
		time,
		endTime,
		personIds,
		info: false,
		chore: false,
		needed: null,
		fromLocationId: null,
		locationId: null,
		...o
	}) as unknown as ScheduleItem;
assert.deepEqual(hourRange([]), [8, 20]);
assert.deepEqual(hourRange([item('09:15', '12:30', [])], 1), [8, 14]);
assert.deepEqual(hourRange([item('00:10', null, []), item('23:30', '00:30', [])], 1), [0, 24]);

// Gemeinsam frei: Hinweise zählen nicht, Fahrten schon, Fremdes und unter 15 Minuten nicht
const p = (id: number, presences: { from: string; to: string }[] = []) => ({ id, presences });
const plan = [
	item('09:00', '10:00', [1]),
	item('09:30', '11:00', [2]),
	item('11:10', '12:00', [1], { fromLocationId: 5, info: true }),
	item('12:00', '13:00', [1], { info: true }),
	item('14:00', '15:00', [3]),
	item('15:00', null, [2])
];
const free = (people: ReturnType<typeof p>[], date: string | null = null) =>
	freeTogether(people, plan, date, [h('08:00'), h('18:00')]);
assert.deepEqual(free([p(1), p(2)]), [
	[h('08:00'), h('09:00')],
	[h('12:00'), h('15:00')],
	[h('15:30'), h('18:00')]
]);
// Wer nicht da ist, ist nicht frei
assert.deepEqual(
	free([p(1), p(2, [{ from: '2091-01-01 13:00', to: '2091-01-01 17:00' }])], '2091-01-01'),
	[
		[h('13:00'), h('15:00')],
		[h('15:30'), h('17:00')]
	]
);

assert.deepEqual([0, 3, 4, 10, 11].map(strength), [1, 1, 2, 2, 3]);

const loc = (id: number, parentId: number | null) =>
	({ id, parentId, name: `Ort ${id}`, lat: null, lng: null }) as Location;
const locations = [loc(1, null), loc(2, 1), loc(3, null)];
const groups = [
	{ id: 1, name: 'A', personIds: [1] },
	{ id: 2, name: 'B', personIds: [2, 3] }
] as Group[];
const names = (by: 'art' | 'ort' | 'gruppe', i: ScheduleItem) =>
	colorizer(by, groups, indexLocations(locations), [i])(i).map((c) => c.name);
assert.deepEqual(names('art', item('09:00', null, [], { fromLocationId: 1 })), ['Shuttle']);
assert.deepEqual(names('ort', item('09:00', null, [], { locationId: 2 })), ['Ort 1']);
assert.deepEqual(names('gruppe', item('09:00', null, [1, 3])), ['A', 'B']);
assert.deepEqual(names('gruppe', item('09:00', null, [9])), []);
// Mehr als sieben Orte: die häufigsten bekommen die Farben, auch wenn sie in der Liste hinten stehen
{
	const many = Array.from({ length: 12 }, (_, n) => ({
		id: n + 1,
		name: `O${n + 1}`,
		parentId: null
	}));
	const at = (locationId: number) => item('09:00', null, [], { locationId });
	const day = [...many.map((l) => at(l.id)), ...[8, 9, 10, 11, 12].map(at)];
	const hue = colorizer('ort', [], indexLocations(many as unknown as Location[]), day);
	const colored = many.filter((l) => hue(at(l.id))[0].name !== 'Weitere Orte').map((l) => l.id);
	assert.deepEqual(colored, [1, 2, 8, 9, 10, 11, 12]);
	assert.equal(new Set(colored.map((id) => hue(at(id))[0].color)).size, 7);
}
console.log('check-day-grid: ok');
