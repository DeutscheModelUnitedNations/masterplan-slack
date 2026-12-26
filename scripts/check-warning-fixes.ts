// Selbsttest für „Lösen“ und „Öffnen“ an Warnungen (#lib/warningFixes): bun scripts/check-warning-fixes.ts
// Wendet jeden Vorschlag an und prüft mit dem echten Lagebild, dass die Warnung dann weg ist und keine
// neue wichtige dazukommt.
import assert from 'node:assert/strict';
import { indexLocations } from '../src/lib/locations';
import { situation, vehicleTripsOf, warningSections, type WarningKind } from '../src/lib/positions';
import type { Person, ScheduleItem, Vehicle } from '../src/lib/types';
import { compareFor, fixesFor, type Fix } from '../src/lib/warningFixes';

const DATE = '2091-01-01';
const index = indexLocations([
	{ id: 1, name: 'Hotel', parentId: null, lat: null, lng: null },
	{ id: 2, name: 'Landtag', parentId: null, lat: null, lng: null }
]);
const person = (id: number, name: string, o: Partial<Person> = {}) =>
	({ id, name, presences: [], noDriving: false, ...o }) as Person;
const people = [
	person(1, 'Anna'),
	person(2, 'Ben'),
	person(3, 'Cem'),
	person(4, 'Dana', { noDriving: true }),
	person(5, 'Emil', { presences: [{ from: '2091-01-02 00:00', to: '2091-01-03 00:00' }] })
];
const vehicle = (id: number, seats: number, o: Partial<Vehicle> = {}) =>
	({
		id,
		eventId: 1,
		name: `V${id}`,
		seats,
		plate: null,
		availableFrom: null,
		availableUntil: null,
		icon: 'van',
		...o
	}) as Vehicle;
const vehicles = [
	vehicle(1, 2),
	vehicle(2, 8),
	vehicle(3, 3, { availableFrom: '2091-01-01T18:00' })
];
const item = (id: number, o: Partial<ScheduleItem>) =>
	({
		id,
		dayId: 1,
		title: `P${id}`,
		time: '10:00',
		endTime: '11:00',
		timeNote: null,
		locationId: null,
		fromLocationId: null,
		locationLabel: null,
		sortOrder: id,
		shuttleDetail: 'all',
		teamInfo: false,
		info: false,
		chore: false,
		needed: null,
		personIds: [],
		driverIds: [],
		responsibleIds: [],
		missedIds: [],
		departedAt: null,
		arrivedAt: null,
		splitId: null,
		vehicle: vehicles.find((v) => v.id === o.vehicleId) ?? null,
		vehicleId: null,
		...o
	}) as unknown as ScheduleItem;

function look(items: ScheduleItem[]) {
	const days = [{ id: 1, date: DATE, items, starts: new Map(people.map((p) => [p.id, 1])) }];
	const { warnings, starts } = situation(
		days,
		1,
		people,
		index,
		{ date: '2090-01-01', minutes: 0 },
		10
	);
	const ctx = {
		items,
		date: DATE,
		people,
		vehicles,
		chores: [],
		index,
		trips: vehicleTripsOf(days),
		plan: { starts, shuttles: items.filter((i) => i.fromLocationId != null) }
	};
	return { warnings, sections: warningSections(warnings), ctx };
}
const apply = (items: ScheduleItem[], f: Fix) =>
	items.map((i) => {
		if (i.id !== f.itemId) return i;
		const { people: who, ...rest } = f.next!;
		return {
			...i,
			...rest,
			vehicle: vehicles.find((v) => v.id === rest.vehicleId) ?? null,
			personIds: who.map((p) => p.id),
			driverIds: who.filter((p) => p.driver).map((p) => p.id),
			responsibleIds: who.filter((p) => p.responsible).map((p) => p.id)
		} as ScheduleItem;
	});
function solve(kind: WarningKind, items: ScheduleItem[], expected: string[]) {
	const before = look(items);
	const row = before.sections.flatMap((s) => s.rows).find((r) => r.kind === kind);
	assert.ok(row, `${kind}: Warnung fehlt`);
	const fixes = fixesFor(row, before.ctx);
	assert.deepEqual(
		fixes.map((f) => `${f.itemId} ${f.lead ? `${f.lead}: ` : ''}${f.label}`),
		expected,
		kind
	);
	for (const f of fixes.filter((f) => f.next)) {
		const after = look(apply(items, f));
		assert.ok(
			!after.warnings.some((w) => row.keys.includes(w.key)),
			`${kind}: „${f.label}“ löst nicht`
		);
		const urgent = (l: typeof after) =>
			l.sections.filter((s) => s.urgent).flatMap((s) => s.rows).length;
		assert.ok(urgent(after) <= urgent(before), `${kind}: „${f.label}“ macht neue Probleme`);
	}
	return { row, fixes };
}

// Doppelbelegung: austragen nur, wo jemand übrig bleibt; Ersatz ist frei und da (nicht Ben, nicht Emil)
const booked = solve(
	'double_booked',
	[
		item(1, { personIds: [1, 2], responsibleIds: [1], locationId: 1 }),
		item(2, { personIds: [1], time: '10:30', locationId: 1 })
	],
	[
		'1 Anna austragen',
		'1 Stattdessen: Cem',
		'1 Stattdessen: Dana',
		'2 Stattdessen: Cem',
		'2 Stattdessen: Dana'
	]
);
assert.equal(booked.fixes[0].hint, 'Danach ist dort niemand verantwortlich.');
assert.deepEqual(booked.fixes[1].next!.people[0], { id: 3, driver: false, responsible: true });
assert.deepEqual(
	compareFor(booked.row, look([item(1, { locationId: 1 }), item(2, { locationId: 2 })]).ctx.items),
	{
		left: ['p1'],
		right: ['o1', 'o2'],
		itemIds: [1, 2]
	}
);

const ride = { fromLocationId: 1, locationId: 2 };
// Zwei Shuttles: das jeweils andere fällt weg; am Steuer ersetzt nur, wer fahren kann/will
solve(
	'overlap',
	[
		item(1, { ...ride, personIds: [1, 2], driverIds: [1] }),
		item(2, { ...ride, personIds: [1, 4], time: '10:30' })
	],
	['1 Anna austragen', '2 Anna austragen', '1 Stattdessen als Fahrer*in: Cem']
);
solve(
	'absent',
	[item(1, { personIds: [5, 1] })],
	['1 Emil austragen', '1 Stattdessen: Ben', '1 Stattdessen: Cem', '1 Stattdessen: Dana']
);
// Zwei fehlen: vorgeschlagen wird, wer frei ist
const few = solve(
	'understaffed',
	[item(1, { personIds: [1], needed: 3 }), item(2, { personIds: [2] })],
	['1 Dazu einteilen: Cem', '1 Dazu einteilen: Dana']
);
assert.deepEqual(
	few.fixes[0].next!.people.map((p) => p.id),
	[1, 3]
);
assert.deepEqual(compareFor(few.row, look([item(1, { personIds: [1] })]).ctx.items).left, ['p1']);
// Termin im Landtag, Person noch im Hotel: im Shuttle davor mitfahren
solve(
	'plan_mismatch',
	[
		item(1, { ...ride, personIds: [2], time: '09:00', endTime: '09:30' }),
		item(2, { personIds: [1, 2], locationId: 2 })
	],
	['1 Anna mitfahren lassen', '2 Anna austragen']
);
solve(
	'no_driving',
	[item(1, { ...ride, personIds: [4, 1], driverIds: [4] })],
	['1 Als Fahrer*in: Anna']
);
solve(
	'no_driving',
	[item(1, { ...ride, personIds: [4], driverIds: [4] })],
	['1 Als Fahrer*in: Anna', '1 Als Fahrer*in: Ben', '1 Als Fahrer*in: Cem']
);
solve(
	'overbooked',
	[item(1, { ...ride, personIds: [1, 2, 3], driverIds: [1], vehicleId: 1 })],
	['1 Anderes Fahrzeug: V2', '1 Auf Fahrzeuge aufteilen']
);
solve(
	'vehicle_double',
	[
		item(1, { ...ride, personIds: [1], vehicleId: 1 }),
		item(2, { ...ride, personIds: [2], vehicleId: 1, time: '10:30' })
	],
	['1 Anderes Fahrzeug: V2', '2 Anderes Fahrzeug: V2']
);
solve(
	'vehicle_unavailable',
	[item(1, { ...ride, personIds: [1], vehicleId: 3 })],
	['1 Anderes Fahrzeug: V1']
);
const away = solve(
	'vehicle_away',
	[
		item(1, { ...ride, personIds: [1], vehicleId: 1, time: '08:00', endTime: '08:30' }),
		item(2, { ...ride, personIds: [2], vehicleId: 1 })
	],
	['2 Leerfahrt anlegen', '2 Anderes Fahrzeug: V2']
);
assert.deepEqual(compareFor(away.row, look([item(2, { ...ride, vehicleId: 1 })]).ctx.items).left, [
	'f1'
]);

// Abgefahrene Fahrten bleiben unangetastet
const gone = look([
	item(1, { ...ride, personIds: [4, 1], driverIds: [4], departedAt: new Date() as never })
]);
assert.deepEqual(
	fixesFor(
		gone.sections.flatMap((s) => s.rows).find((r) => r.kind === 'no_driving')!,
		gone.ctx
	),
	[]
);

console.log('warning-fixes ok');
