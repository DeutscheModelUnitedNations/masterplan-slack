// Selbsttest für die Slack-Nachrichten zu Fahrten: bun scripts/check-shuttle-slack.ts
import assert from 'node:assert/strict';
import { delayText, planSplit, splitBase, splitTitle, vehicleBefore } from '../src/lib/shuttles';
import {
	absoluteMinutes,
	canTest,
	dueAlerts,
	dueKinds,
	peopleChanges,
	peopleModal,
	renderAlerts,
	renderTrip
} from '../src/lib/shuttleSlack';

type Trip = Parameters<typeof dueKinds>[0];
const trip = (o: Partial<Trip> = {}): Trip => ({
	id: 1,
	time: '23:50',
	endTime: '00:20',
	timeNote: null,
	title: 'Shuttle',
	locationLabel: 'Hotel → <Landtag>',
	shuttleDetail: 'all',
	vehicle: null,
	location: null,
	personIds: [1, 2],
	driverIds: [1],
	missedIds: [],
	addedIds: [],
	departedAt: null,
	arrivedAt: null,
	delayMinutes: 0,
	...o
});
const D = '2026-03-08';
const at = (m: number) => absoluteMinutes(D, 23 * 60 + 50) + m; // Minuten nach der Abfahrt
const due = (m: number, o: Partial<Trip> = {}, lead = 10, late = 10) =>
	dueKinds(trip(o), D, at(m), lead, late);
const gone = { departedAt: new Date() };

assert.deepEqual(due(-11), []);
assert.deepEqual(due(-10), ['trip']);
assert.deepEqual(due(9), ['trip']);
assert.deepEqual(due(10), ['late_departure'], 'auch nach Mitternacht');
assert.deepEqual(due(70), [], 'alte Fahrten lösen nichts aus');
assert.deepEqual(
	due(0, {}, 10, 0),
	['trip'],
	'Schwelle 0: erst die Nachricht, dann die Erinnerung'
);
assert.deepEqual(due(39, gone), []);
assert.deepEqual(due(40, gone), ['late_arrival']);
assert.deepEqual(due(40, { ...gone, endTime: null }), []);
assert.deepEqual(due(40, { ...gone, arrivedAt: new Date() }), []);
assert.deepEqual(due(0, { time: null }), []);

assert.deepEqual(
	(['trip', 'late_departure', 'late_arrival'] as const).map((k) => [
		canTest(trip(), k),
		canTest(trip(gone), k),
		canTest(trip({ ...gone, arrivedAt: new Date() }), k)
	]),
	[
		[true, true, true],
		[true, false, false],
		[false, true, false]
	]
);

// Verspätung verschiebt alles, auch über Mitternacht
assert.deepEqual(
	[due(-10, { delayMinutes: 20 }), due(10, { delayMinutes: 20 }), due(30, { delayMinutes: 20 })],
	[[], ['trip'], ['late_departure']]
);
assert.deepEqual(
	[due(40, { ...gone, delayMinutes: 20 }), due(60, { ...gone, delayMinutes: 20 })],
	[[], ['late_arrival']]
);
assert.equal(delayText(trip({ delayMinutes: 20 })), '+20 Min., Abfahrt ca. 00:10');
assert.equal(delayText(trip({ ...gone, delayMinutes: 20 })), '+20 Min., Ankunft ca. 00:40');
assert.equal(delayText(trip({ ...gone, endTime: null, delayMinutes: 20 })), '+20 Min.');

const show = (o: Partial<Trip>, personId: number | null) =>
	JSON.stringify(
		renderTrip(trip(o), {
			personId,
			kind: 'trip',
			nameOf: (id) => `P${id}`,
			clock: () => '12:00',
			departedBy: '<!channel>'
		})
	);
assert.ok(show({}, 1).includes('"Losgefahren"') && show({}, 1).includes('Mitfahrende ändern'));
assert.ok(show({}, 2).includes('Mitfahrende ändern'), 'auch wer nur mitfährt');
assert.ok(show(gone, 2).includes('Angekommen') && !show(gone, 2).includes('"Losgefahren"'));
assert.ok(
	!show(gone, 2).includes('<!channel>') && !show({}, 2).includes('<Landtag>'),
	'Steuerzeichen maskiert'
);
assert.ok(
	!show({}, 2).includes('zurücknehmen') && show(gone, 2).includes('Losgefahren zurücknehmen')
);
const done = show({ ...gone, arrivedAt: new Date() }, 2);
assert.ok(
	done.includes('Ankunft zurücknehmen') &&
		!done.includes('Mitfahrende ändern') &&
		!done.includes('Losgefahren zurücknehmen')
);
const gap = show({ personIds: [1, 2, 3], missedIds: [2] }, null);
assert.ok(
	gap.includes('Mitfahrende: P3') && gap.includes('2 von 3 dabei · fehlt: P2'),
	'Fehlende nicht unter Mitfahrende'
);
assert.ok(show({}, 9).includes('nicht mehr eingeteilt') && !show({}, 9).includes('"actions"'));

assert.ok(
	show({ vehicle: { id: 1, eventId: 1, name: 'Bus 1', seats: 8, plate: 'KI-AB 12' } }, 2).includes(
		'Fahrzeug: Bus 1 (KI-AB 12)'
	)
);
// Symbol des Fahrzeugs als Emoji, ohne Fahrzeug der Van
const truck = {
	id: 1,
	eventId: 1,
	name: 'Sprinter',
	seats: 3,
	plate: null,
	icon: 'truck' as const
};
assert.ok(show({ vehicle: truck }, 2).includes('🚚 *') && show({}, 2).includes('🚐 *'));

const place = {
	id: 1,
	eventId: 1,
	name: 'Landtag',
	scope: 'event' as const,
	lat: 54.33,
	lng: 10.15,
	address: 'Düsternbrooker Weg 70',
	parentId: null
};
assert.ok(
	show({ location: place }, 2).includes('destination=54.33,10.15') &&
		show({ location: place }, 2).includes('Düsternbrooker Weg 70')
);
assert.ok(
	show({ location: { ...place, lat: null, lng: null } }, 2).includes(
		'destination=D%C3%BCsternbrooker%20Weg%2070'
	),
	'ohne Koordinate über die Adresse'
);
assert.ok(
	!show({}, 2).includes('Route starten') &&
		!show({ location: place, ...gone, arrivedAt: new Date() }, 2).includes('Route starten')
);

// Slack lehnt mehr als 100 Optionen je Gruppe und unbekannte Vorauswahl ab.
const roster = Array.from({ length: 250 }, (_, i) => ({
	id: i + 1,
	name: `P${i + 1}`,
	busy: i % 50 === 2 ? '08:00 Hotel → Landtag' : null,
	place: (['here', 'away', 'unknown'] as const)[i % 3],
	absent: i % 10 === 8
}));
const modal = JSON.parse(
	JSON.stringify(peopleModal(trip({ personIds: [1, 2, 3], addedIds: [3], missedIds: [2] }), roster))
);
const [missed, added] = modal.blocks.slice(1).map((b: any) => b.element);
assert.deepEqual(
	missed.initial_options.map((o: any) => o.value),
	['2']
);
assert.deepEqual(
	added.initial_options.map((o: any) => o.value),
	['3']
);
assert.ok(added.option_groups.every((g: any) => g.options.length <= 100));
assert.equal(added.option_groups.flatMap((g: any) => g.options).length, 248);
assert.deepEqual(
	[...new Set(added.option_groups.map((g: any) => g.label.text))],
	[
		'An deinem Ort',
		'An einem anderen Ort',
		'Zur gleichen Zeit schon in einem anderen Shuttle',
		'Abwesend'
	]
);
assert.equal(
	added.option_groups.filter((g: any) => g.label.text === 'Abwesend').flatMap((g: any) => g.options)
		.length,
	25
);
assert.ok(
	!added.option_groups.some(
		(g: any) => g.label.text !== 'Abwesend' && g.options.some((o: any) => o.value === '9')
	),
	'Abwesende nur dort'
);
assert.ok(
	added.option_groups.some(
		(g: any) =>
			g.label.text === 'An einem anderen Ort' &&
			g.options.some((o: any) => o.text.text === 'P6 (Ort unbekannt)')
	)
);

assert.deepEqual(
	peopleChanges({ item: 1, missed: [1], added: [3] }, { missed: [2], added: [3, 4] }),
	{ missed: [2], present: [1], added: [4], removed: [] }
);

// Meldungen ans Orga-Team: Fahrt 10:00-10:30
const ride = { ...trip({ time: '10:00', endTime: '10:30', missedIds: [2] }), fromLocationId: 1 };
const event = {
	...trip({ id: 2, time: '11:00', endTime: null, title: 'Sitzung' }),
	fromLocationId: null
};
const warn = (kind: any, itemId: number, o = {}) => ({
	key: `${kind}:${itemId}`,
	kind,
	personId: 1,
	itemId,
	text: kind,
	parts: [],
	muted: false,
	...o
});
const keys = (w: any[], now: number, all = false, items: any[] = [ride, event]) =>
	dueAlerts(w, items, (id) => `P${id}`, now, all).map((a) => a.key);
assert.deepEqual(keys([], 600), ['missed:1:2']);
assert.deepEqual(keys([], 800), [], 'längst vorbei');
assert.ok(
	keys([warn('late_departure', 1)], 611).includes('late_departure:1') &&
		!keys([warn('late_departure', 1)], 800).includes('late_departure:1')
);
const wrong = [warn('plan_mismatch', 2), warn('live_mismatch', 2)];
assert.deepEqual(
	keys(wrong, 635).filter((k) => k.startsWith('place')),
	['place:1:2'],
	'Plan und live: eine Meldung'
);
assert.deepEqual(
	keys(wrong, 620).filter((k) => k.startsWith('place')),
	[],
	'mehr als 30 Minuten vorher'
);
assert.deepEqual(
	keys([warn('live_mismatch', 2, { muted: true }), warn('overlap', 1)], 600, true),
	['missed:1:2'],
	'stumm und reine Planung nicht'
);
assert.ok(keys([], 600, false, [{ ...ride, delayMinutes: 10 }]).includes('delay:1:10'));
const many = renderAlerts(
	Array.from({ length: 80 }, (_, i) => ({ key: `${i}`, text: 'x'.repeat(500) })),
	'T',
	'http://x'
);
assert.ok(
	JSON.stringify(many).includes('50 weitere') &&
		many.blocks.every((b: any) => b.text.text.length <= 3000)
);
// Fahrzeug: wo steht es vor einer Fahrt, ist es zeitgleich verplant
const vt = (
	id: number,
	date: string,
	time: string | null,
	endTime: string | null,
	locationId: number,
	vehicleId = 1
) => ({ id, vehicleId, date, time, endTime, fromLocationId: 9, locationId, title: `t${id}` });
const vtrips = [
	vt(1, '2091-03-12', '22:00', '22:20', 5),
	vt(2, '2091-03-13', '08:00', '08:20', 6),
	vt(3, '2091-03-13', null, null, 7),
	vt(4, '2091-03-13', '08:00', '08:20', 8, 2)
];
const vb = (date: string, time: string, endTime: string | null = null, id: number | null = null) =>
	vehicleBefore(vtrips, 1, { id, date, time, endTime });
assert.equal(vb('2091-03-13', '07:00').last?.id, 1, 'Vortag zählt');
assert.equal(vb('2091-03-13', '07:00').busy, null);
assert.equal(vb('2091-03-13', '08:10', '08:30').busy?.id, 2, 'zeitgleich');
assert.equal(
	vb('2091-03-13', '09:00').last?.id,
	2,
	'ohne Uhrzeit und anderes Fahrzeug zählen nicht'
);
assert.equal(vb('2091-03-13', '08:00', '08:20', 2).busy, null, 'sich selbst nicht');
// Fahrt aufteilen
assert.equal(splitTitle('Hin (1/3)', 2, 2), 'Hin (2/2)');
assert.equal(splitTitle('Hin (2/3)', 1, 1), 'Hin');
assert.equal(splitBase('Shuttle (C) (1/2)'), 'Shuttle (C)');
{
	const ids = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10];
	const groups = [
		{ id: 100, personIds: [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11] },
		{ id: 101, personIds: [2, 3, 4, 5] },
		{ id: 102, personIds: [6, 7, 8] }
	];
	const parts = planSplit(
		ids,
		[
			{ id: 1, seats: 5 },
			{ id: 2, seats: 5 }
		],
		{ drivers: [9], lastDrivers: new Map([[2, [10, 1]]]), noDriving: new Set([10]), groups }
	);
	assert.deepEqual(
		parts.map((p) => p.driverIds),
		[[9], [1]],
		'bisherige Fahrer*in, dann letzte Fahrer*in ohne „kann/will nicht“'
	);
	const where = (p: number) => parts.findIndex((x) => x.personIds.includes(p));
	assert.ok(
		[2, 3, 4, 5].every((p) => where(p) === where(2)) &&
			[6, 7, 8].every((p) => where(p) === where(6)),
		JSON.stringify(parts)
	);
	assert.deepEqual(parts.map((p) => p.personIds.length).sort(), [5, 5]);
	assert.equal(new Set(parts.flatMap((p) => p.personIds)).size, 10, 'alle genau einmal');
	assert.deepEqual(planSplit(ids, [], { groups }), [], 'noch kein Fahrzeug gewählt');
	const any = planSplit(
		[1, 2, 3],
		[
			{ id: 1, seats: 2 },
			{ id: 2, seats: 2 }
		],
		{ drivers: [1], noDriving: new Set([2]) }
	);
	assert.deepEqual(
		any.map((p) => p.driverIds),
		[[1], [3]],
		'jedes Fahrzeug bekommt jemanden, der fahren kann/will'
	);
	const vs = [
		{ id: 1, seats: 9 },
		{ id: 2, seats: 5 },
		{ id: 3, seats: 50 }
	];
	const sizes = (mode: 'even' | 'small' | 'large') =>
		planSplit(ids, vs, { mode }).map((p) => p.personIds.length);
	assert.deepEqual(sizes('small'), [4, 5, 1], 'kleine zuerst (jedes Fahrzeug hat eine Fahrer*in)');
	assert.deepEqual(sizes('large'), [1, 1, 8], 'große zuerst');
	assert.ok(
		sizes('even').every((n) => n > 0),
		'gleichmäßig: alle bekommen welche ' + sizes('even')
	);
	const over = planSplit(ids, [
		{ id: 1, seats: 3 },
		{ id: 2, seats: 4 }
	]);
	assert.equal(
		over.reduce((n, p) => n + p.personIds.length, 0),
		10,
		'zu wenig Plätze: trotzdem alle verteilt'
	);
}
console.log('shuttle-slack ok');
