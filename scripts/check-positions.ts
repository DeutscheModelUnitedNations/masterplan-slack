// Selbsttest für das Lagebild (Positionen und Warnungen): bun scripts/check-positions.ts
import assert from 'node:assert/strict';
import { indexLocations, searchLocations } from '../src/lib/locations';
import { outsideRental } from '../src/lib/shuttles';
import {
	plannedFrom,
	plannedPosition,
	situation,
	createSituation,
	missingTransfer,
	transferDriver,
	type DayInput,
	groupWarnings,
	PLANNING_KINDS,
	warningSections,
	type WarningKind
} from '../src/lib/positions';

const index = indexLocations([
	{ id: 1, name: 'Hotel', parentId: null, lat: null, lng: null },
	{ id: 2, name: 'Landtag', parentId: null, lat: null, lng: null },
	{ id: 3, name: 'Plenarsaal', parentId: 2, lat: null, lng: null },
	{ id: 4, name: 'Mensa', parentId: null, lat: null, lng: null }
]);
const item = (
	o: Partial<DayInput['items'][number]> & { id: number }
): DayInput['items'][number] => ({
	time: null,
	endTime: null,
	timeNote: null,
	title: `Punkt ${o.id}`,
	locationId: null,
	fromLocationId: null,
	locationLabel: null,
	sortOrder: o.id,
	personIds: [],
	missedIds: [],
	info: false,
	chore: false,
	needed: null,
	departedAt: null,
	arrivedAt: null,
	...o
});

// Person 10 startet im Hotel, 11 hat keinen Startort (= Start ihres ersten Shuttles).
const shuttleA = item({
	id: 1,
	time: '08:00',
	fromLocationId: 1,
	locationId: 2,
	personIds: [10, 11],
	departedAt: new Date()
});
const shuttleB = item({ id: 2, time: '08:00', fromLocationId: 4, locationId: 1, personIds: [11] });
const plenum = item({ id: 3, time: '09:00', title: 'Plenum', locationId: 3, personIds: [10, 11] });
const lunch = item({ id: 4, time: '12:00', title: 'Mittag', locationId: 4, personIds: [10] });
const days: DayInput[] = [
	{
		id: 100,
		date: '2091-01-01',
		items: [shuttleA, shuttleB, plenum, lunch],
		starts: new Map([[10, 1]])
	},
	{ id: 101, date: '2091-01-02', items: [], starts: new Map() }
];
const people = [
	{ id: 10, name: 'A' },
	{ id: 11, name: 'B' }
];
const now = { date: '2091-01-01', minutes: 8 * 60 + 30 };

let r = situation(days, 100, people, index, now, 10);
const kinds = (p: number | null) =>
	r.warnings
		.filter((w) => w.personId === p)
		.map((w) => w.kind)
		.sort();
assert.deepEqual(
	r.positions.get(10),
	{ kind: 'transit', itemId: 1 },
	'Shuttle A losgefahren: unterwegs'
);
assert.equal(r.starts.get(10), 1, 'Tagesbeginn: eigener Startort');
assert.equal(r.starts.get(11), 1, 'Tagesbeginn ohne Startort: Start des ersten Shuttles');
assert.deepEqual(
	kinds(10),
	['plan_mismatch'],
	'Plenarsaal liegt im Landtag (keine Warnung), Mittag in der Mensa schon'
);
assert.deepEqual(
	kinds(11),
	['chain', 'overlap', 'plan_mismatch'],
	'B: zwei Shuttles um 08:00, B startet in der Mensa (ist im Landtag) und landet vor dem Plenum im Hotel'
);
assert.deepEqual(
	kinds(null),
	['late_departure'],
	'Shuttle B 30 Minuten nach Beginn nicht losgefahren'
);

// Warnungen bestehen aus Teilen: Person und Shuttles verlinkbar, zusammen ergeben sie den Text.
const ov = r.warnings.find((w) => w.kind === 'overlap')!;
assert.deepEqual(
	ov.parts.filter((x) => typeof x !== 'string'),
	[
		{ personId: 11, text: 'B' },
		{ itemId: 1, text: '08:00 Punkt 1' },
		{ itemId: 2, text: '08:00 Punkt 2' }
	]
);
assert.equal(ov.parts.map((x) => (typeof x === 'string' ? x : x.text)).join(''), ov.text);

// Doppelbelegung: eine Warnung pro Paar, nur zwischen Terminen.
{
	const talk = item({
		id: 20,
		time: '13:00',
		endTime: '14:00',
		title: 'Sitzung',
		locationId: 3,
		personIds: [10, 11]
	});
	const meal = item({
		id: 21,
		time: '13:30',
		endTime: '14:30',
		title: 'Essen',
		locationId: 4,
		personIds: [10, 11]
	});
	const room = item({ id: 22, time: '13:30', title: 'Nebenan', locationId: 2, personIds: [10] });
	const note = item({
		id: 23,
		time: '13:00',
		endTime: '14:00',
		title: 'Packen',
		locationId: 4,
		personIds: [10, 11],
		info: true
	});
	const after = item({ id: 24, time: '14:30', title: 'Danach', personIds: [10] });
	const run = (items: DayInput['items']) =>
		situation(
			[{ id: 1, date: null, items, starts: new Map() }],
			1,
			people,
			index,
			now,
			10
		).warnings.filter((w) => w.kind === 'double_booked');
	const d = run([talk, meal, room, note, after]);
	assert.deepEqual(
		d.map((w) => [w.text, w.personIds]),
		[
			['„Sitzung“ (13:00–14:00) und „Essen“ (13:30–14:30) an verschiedenen Orten: A, B', [10, 11]],
			['„Essen“ (13:30–14:30) und „Nebenan“ (13:30) an verschiedenen Orten: A', [10]],
			['„Sitzung“ (13:00–14:00) und „Nebenan“ (13:30): A', [10]]
		]
	);
	assert.equal(run([shuttleA, shuttleB]).length, 0, 'zwei Shuttles meldet schon overlap');
	assert.equal(
		run([
			item({ id: 30, time: '23:30', endTime: '01:00', personIds: [10] }),
			item({ id: 31, time: '23:45', personIds: [10] })
		]).length,
		1,
		'über Mitternacht'
	);
	const hint = situation(
		[
			{ id: 1, date: null, items: [shuttleA, { ...lunch, info: true }], starts: new Map([[10, 1]]) }
		],
		1,
		people,
		index,
		now,
		10
	);
	assert.deepEqual(hint.warnings, [], 'Hinweis woanders: keine Warnung');
}

// Vergessene Bestätigung: die letzte abgehakte Fahrt zählt. Über Mitternacht erst nach der geplanten Ankunft verspätet.
{
	const forgotten = item({
		id: 40,
		time: '08:00',
		fromLocationId: 4,
		locationId: 2,
		personIds: [10]
	});
	const later = item({
		id: 41,
		time: '12:00',
		fromLocationId: 2,
		locationId: 3,
		personIds: [10],
		departedAt: new Date(),
		arrivedAt: new Date()
	});
	const day = (items: DayInput['items']) => [
		{ id: 1, date: now.date, items, starts: new Map([[10, 4]]) }
	];
	assert.deepEqual(
		situation(day([forgotten, later]), 1, people, index, now, 10).positions.get(10),
		{ kind: 'at', locationId: 3 }
	);
	assert.deepEqual(situation(day([forgotten]), 1, people, index, now, 10).positions.get(10), {
		kind: 'at',
		locationId: 4
	});
	const night = item({
		id: 42,
		time: '23:45',
		endTime: '00:10',
		fromLocationId: 2,
		locationId: 4,
		personIds: [10],
		departedAt: new Date()
	});
	const late = (date: string, minutes: number) =>
		situation(day([night]), 1, people, index, { date, minutes }, 10).warnings.some(
			(w) => w.kind === 'late_arrival'
		);
	const next = new Date(Date.parse(now.date) + 86_400_000).toISOString().slice(0, 10);
	assert.deepEqual([late(now.date, 1426), late(next, 15), late(next, 21)], [false, false, true]);
}

// Vortag: geplant im Landtag, live noch im Hotel (A nie angekommen).
const s = createSituation(days, index);
assert.equal(s.dayStart(1, 10, false), 2);
assert.equal(s.dayStart(1, 10, true), 1);

// A angekommen, aber 10 nicht mitgefahren: bleibt im Hotel, hat gleich das Plenum im Landtag.
shuttleA.arrivedAt = new Date();
shuttleA.missedIds = [10];
r = situation(days, 100, people, index, now, 10);
assert.deepEqual(r.positions.get(10), { kind: 'at', locationId: 1 });
assert.ok(
	r.warnings.some((w) => w.kind === 'live_mismatch' && w.personId === 10 && w.itemId === 3),
	'live: verpasstes Shuttle, Plenum woanders'
);
assert.deepEqual(
	r.positions.get(11),
	{ kind: 'at', locationId: 2 },
	'B mit A im Landtag angekommen'
);

// Schlüssel ändern sich mit den Daten (Stummschalten gilt dann nicht mehr).
const before = r.warnings.find((w) => w.kind === 'plan_mismatch')!.key;
lunch.locationId = 1;
r = situation(days, 100, people, index, now, 10);
assert.notEqual(r.warnings.find((w) => w.kind === 'plan_mismatch')?.key, before);

// Editor-Hinweis: wo steigt 10 um 08:00 ein (vor Shuttle A), wo ist 10 um 09:00 (danach)?
assert.equal(plannedFrom(1, days[0].items, 10, 8 * 60, true), 1);
assert.equal(plannedFrom(1, days[0].items, 10, 9 * 60), 2);

// Zeitleiste: vor, während und nach der Fahrt; ohne Endzeit sofort am Ziel; über Mitternacht.
const ride = item({
	id: 5,
	time: '10:00',
	endTime: '10:20',
	fromLocationId: 1,
	locationId: 2,
	personIds: [10]
});
const back = item({ id: 6, time: '12:00', fromLocationId: 2, locationId: 1, personIds: [10] });
const late = item({
	id: 7,
	time: '23:45',
	endTime: '00:10',
	fromLocationId: 1,
	locationId: 4,
	personIds: [10]
});
const untimed = item({ id: 8, fromLocationId: 1, locationId: 4, personIds: [10] });
const at = (m: number) => plannedPosition(1, [untimed, late, back, ride], 10, m);
assert.deepEqual(at(599), { kind: 'at', locationId: 1 });
assert.deepEqual(at(600), { kind: 'transit', itemId: 5 });
assert.deepEqual(at(620), { kind: 'at', locationId: 2 });
assert.deepEqual(at(720), { kind: 'at', locationId: 1 });
assert.deepEqual(at(1439), { kind: 'transit', itemId: 7 });
assert.deepEqual(plannedPosition(null, [ride], 11, 700), { kind: 'unknown' });

// Unscharfe Ortssuche
const all = [...index.values()];
assert.equal(
	searchLocations(all, 'plsaal', index)[0]?.loc.name,
	'Plenarsaal',
	'verstreute Buchstaben'
);
assert.equal(searchLocations(all, 'land', index)[0]?.loc.name, 'Landtag', 'Name vor Pfad');
assert.ok(
	searchLocations(all, 'landtag', index).some((r) => r.loc.name === 'Plenarsaal'),
	'Unterorte über den Pfad'
);
assert.equal(searchLocations(all, 'xyz', index).length, 0);

// Gleiche Ursache = eine Zeile
const same = (p: number, text: string, kind: WarningKind = 'chain') => ({
	key: `${kind}:${p}:${text}`,
	kind,
	personId: p,
	itemId: 1,
	text,
	parts: [{ personId: p, text: `P${p}` }, text]
});
const grouped = groupWarnings([
	same(1, ': a'),
	same(2, ': a'),
	same(3, ': b'),
	{ ...same(4, 'spät', 'late_departure'), personId: null, parts: ['spät'] }
]);
assert.deepEqual(
	grouped.map((g) => [
		g.keys.length,
		g.parts.map((x) => (typeof x === 'string' ? x : x.text)).join('')
	]),
	[
		[2, 'P1, P2: a'],
		[1, 'P3: b'],
		[1, 'spät']
	]
);

// Wichtige zuerst, nach Art; Doppelbelegung an zwei Orten ist wichtig, am selben Ort nicht
assert.deepEqual(
	warningSections([
		same(1, ': a'),
		{ ...same(2, ': b', 'double_booked'), apart: false },
		{ ...same(3, ': c', 'double_booked'), apart: true },
		same(4, ': d', 'absent'),
		same(5, ': d', 'absent')
	]).map((x) => [x.urgent, x.title, x.rows.length]),
	[
		[true, 'Eingeteilt, aber nicht da', 1],
		[true, 'Zur gleichen Zeit an zwei Orten', 1],
		[false, 'Fahrt startet woanders', 1],
		[false, 'Zwei Programmpunkte zur gleichen Zeit', 1]
	]
);
// Keine Art fällt durch
for (const kind of [...PLANNING_KINDS, 'live_mismatch', 'late_departure', 'late_arrival'] as const)
	assert.equal(warningSections([same(1, 'x', kind)]).length, 1, kind);

// Fahrzeuge und „Kann/Will nicht fahren“
{
	const bus = { id: 7, name: 'Bus', seats: 1 };
	const a = item({
		id: 50,
		time: '14:00',
		endTime: '14:30',
		fromLocationId: 1,
		locationId: 2,
		personIds: [10, 11],
		driverIds: [11],
		vehicle: bus
	});
	const b = item({
		id: 51,
		time: '14:15',
		fromLocationId: 2,
		locationId: 1,
		personIds: [],
		vehicle: bus
	});
	const c = item({
		id: 52,
		time: '15:00',
		fromLocationId: 2,
		locationId: 1,
		personIds: [10],
		missedIds: [],
		vehicle: bus
	});
	const ppl = [people[0], { ...people[1], noDriving: true }];
	const w = situation([{ ...days[0], items: [a, b, c] }], 100, ppl, index, now, 10).warnings.filter(
		(x) => ['no_driving', 'overbooked', 'vehicle_double'].includes(x.kind)
	);
	assert.deepEqual(
		w.map((x) => `${x.kind}:${x.itemId}`),
		['no_driving:50', 'overbooked:50', 'vehicle_double:51'],
		'c beginnt nach dem Ende von a'
	);
}

// Leerfahrt fehlt: Fahrzeug steht laut Plan (Vortag) im Landtag, die nächste Fahrt startet in der Mensa
{
	const van = { id: 8, name: 'Van', seats: 9 };
	const t1 = item({
		id: 60,
		time: '08:00',
		endTime: '08:20',
		fromLocationId: 1,
		locationId: 2,
		personIds: [10],
		driverIds: [10],
		vehicle: van
	});
	const t2 = item({
		id: 61,
		time: '09:00',
		fromLocationId: 4,
		locationId: 1,
		personIds: [11],
		driverIds: [11],
		vehicle: van
	});
	const vd: DayInput[] = [
		{ id: 200, date: '2091-01-01', items: [t1], starts: new Map([[10, 1]]) },
		{ id: 201, date: '2091-01-02', items: [t2], starts: new Map([[11, 4]]) }
	];
	const m = missingTransfer(vd, index, 61);
	assert.equal(m?.at, 2, 'steht im Landtag');
	const w = situation(vd, 201, people, index, now, 10).warnings.filter(
		(x) => x.kind === 'vehicle_away'
	);
	assert.ok(
		w.length === 1 &&
			w[0].itemId === 61 &&
			w[0].locationId === 2 &&
			w[0].text.includes('Landtag') &&
			w[0].text.includes('am 01.01.'),
		JSON.stringify(w)
	);
	const s2 = createSituation(vd, index);
	assert.equal(
		transferDriver(s2, 1, [11, 10], 2, 8 * 60 + 30, index),
		10,
		'nächste Fahrer*in ist in der Mensa, die letzte im Landtag'
	);
	assert.equal(
		transferDriver(s2, 1, [11, 10], 2, 8 * 60 + 30, index, new Set([10])),
		null,
		'kann/will nicht fahren'
	);
	assert.equal(
		missingTransfer([vd[0], { ...vd[1], items: [{ ...t2, fromLocationId: 3 }] }], index, 61),
		null,
		'Plenarsaal liegt im Landtag'
	);
}

// Mietzeitraum: Fahrt vor der Abholung bzw. nach der Rückgabe
{
	assert.equal(
		outsideRental(
			{ availableFrom: '2091-01-01T10:00', availableUntil: null },
			'2091-01-01',
			'09:30',
			'10:30'
		),
		'from'
	);
	assert.equal(
		outsideRental(
			{ availableFrom: '2091-01-01T10:00', availableUntil: null },
			'2091-01-01',
			'10:00',
			null
		),
		null
	);
	assert.equal(
		outsideRental(
			{ availableFrom: null, availableUntil: '2091-01-02T12:00' },
			'2091-01-02',
			'11:30',
			'12:15'
		),
		'until'
	);
	assert.equal(
		outsideRental(
			{ availableFrom: null, availableUntil: '2091-01-02T12:00' },
			'2091-01-01',
			'23:00',
			'00:30'
		),
		null,
		'über Mitternacht, noch vor „Verfügbar bis“'
	);
	assert.equal(
		outsideRental(
			{ availableFrom: null, availableUntil: '2091-01-02T00:00' },
			'2091-01-01',
			'23:30',
			'00:30'
		),
		'until',
		'eine Ankunft nach Mitternacht zählt zum nächsten Tag'
	);
	assert.equal(
		outsideRental(
			{ availableFrom: '2091-01-01T10:00', availableUntil: null },
			'2091-01-01',
			null,
			null
		),
		null,
		'ohne Uhrzeit keine Prüfung'
	);
	const rent = {
		id: 9,
		name: 'Mietbus',
		seats: 9,
		availableFrom: '2091-01-01T10:00',
		availableUntil: null
	};
	const early = item({
		id: 70,
		time: '09:00',
		fromLocationId: 1,
		locationId: 2,
		personIds: [10],
		vehicle: rent
	});
	const w = situation(
		[{ ...days[0], items: [early] }],
		100,
		people,
		index,
		now,
		10
	).warnings.filter((x) => x.kind === 'vehicle_unavailable');
	assert.ok(
		w.length === 1 &&
			w[0].text.includes('erst ab') &&
			w[0].text.includes('10:00') &&
			w[0].text.includes('davor'),
		JSON.stringify(w)
	);
}

// Ein Tag ohne Datum erbt nichts vom Tag davor.
{
	const loose: DayInput = {
		id: 102,
		date: null,
		items: [item({ id: 40, time: '10:00', title: 'Ciao', locationId: 4, personIds: [10] })],
		starts: new Map()
	};
	assert.equal(situation([...days, loose], 102, people, index, now, 10).starts.get(10), null);
}

// Anwesenheit: Person 10 ist ab 11:30 da, 11 erst am Folgetag.
{
	const away = [
		{ ...people[0], presences: [{ from: '2091-01-01 11:30', to: '2091-01-02 00:00' }] },
		{ ...people[1], presences: [{ from: '2091-01-02 00:00', to: '2091-01-03 00:00' }] }
	];
	const long = item({ id: 30, time: '11:00', endTime: '12:30', title: 'Lang', personIds: [10] });
	const w = situation(
		[{ ...days[0], items: [...days[0].items, long] }, days[1]],
		100,
		away,
		index,
		now,
		10
	).warnings;
	const of = (p: number) =>
		w
			.filter((x) => x.personId === p)
			.map((x) => `${x.kind}:${x.itemId}`)
			.sort();
	assert.deepEqual(
		of(10),
		['absent:1', 'absent:3', 'absent:30', 'plan_mismatch:4'],
		'Mittag ist sie da, aber laut Fahrten woanders'
	);
	assert.ok(w.find((x) => x.itemId === 30)!.text.includes('nur teilweise'));
	assert.deepEqual(
		of(11),
		['absent:1', 'absent:2', 'absent:3', 'overlap:2'],
		'kein falscher Ort für Abwesende'
	);
}

// Mindestbesetzung: nur bei Terminen und Aufgaben, und nur solange welche fehlen
{
	const w = situation(
		[
			{
				...days[0],
				items: [
					item({ id: 60, title: 'Spülen', needed: 3, personIds: [10] }),
					item({ id: 61, needed: 1, personIds: [10] }),
					item({ id: 62, needed: 3, personIds: [10], info: true })
				]
			}
		],
		100,
		people,
		index,
		now,
		10
	).warnings.filter((x) => x.kind === 'understaffed');
	assert.deepEqual(
		w.map((x) => x.text),
		['„Spülen“ (ohne Zeit): 1 von 3 benötigten Personen eingeteilt.']
	);
}

console.log('positions ok');
