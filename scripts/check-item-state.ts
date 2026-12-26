// Selbsttest für den Überschreibschutz: bun scripts/check-item-state.ts
import assert from 'node:assert/strict';
import { describeChanges, mergeStates, sameState, type ItemState } from '../src/lib/itemState';

const names = {
	person: (id: number) => `P${id}`,
	location: (id: number) => `O${id}`,
	day: (id: number) => `T${id}`,
	vehicle: (id: number) => `F${id}`
};
const base: ItemState = {
	dayId: 1,
	time: '08:00',
	endTime: null,
	timeNote: null,
	title: 'Sitzung',
	locationId: 1,
	fromLocationId: null,
	shuttleDetail: 'all',
	vehicleId: null,
	teamInfo: false,
	info: false,
	chore: false,
	needed: null,
	people: [
		{ id: 1, driver: false },
		{ id: 2, driver: false }
	]
};

assert.ok(
	sameState(base, { ...base, people: [...base.people].reverse() }),
	'Reihenfolge der Personen ist egal'
);
assert.ok(
	!sameState(base, {
		...base,
		people: [
			{ id: 1, driver: true },
			{ id: 2, driver: false }
		]
	}),
	'Fahrer*in zählt'
);

const mine = { ...base, title: 'Plenum', people: [...base.people, { id: 3, driver: false }] };
const theirs = {
	...base,
	time: '09:00',
	people: [
		{ id: 1, driver: false },
		{ id: 4, driver: true }
	]
};
let r = mergeStates(base, mine, theirs, names);
assert.deepEqual(r.clashes, []);
assert.deepEqual(
	[r.merged.title, r.merged.time],
	['Plenum', '09:00'],
	'verschiedene Felder: beides bleibt'
);
assert.deepEqual(
	r.merged.people.map((p) => p.id).sort(),
	[1, 3, 4],
	'2 wurde ausgetragen, 3 und 4 kamen dazu'
);

r = mergeStates(
	base,
	{
		...base,
		time: '07:00',
		people: [
			{ id: 1, driver: true },
			{ id: 2, driver: false }
		]
	},
	{ ...theirs, people: [{ id: 2, driver: false }] },
	names
);
assert.deepEqual(r.clashes, ['Von', 'P1'], 'dasselbe geändert');
assert.equal(r.merged.time, '07:00', 'eigene Änderung gewinnt');
assert.deepEqual(
	r.merged.people.find((p) => p.id === 1),
	{ id: 1, driver: true }
);
assert.deepEqual(
	mergeStates(base, theirs, theirs, names).clashes,
	[],
	'gleiche Änderung ist kein Widerspruch'
);

assert.deepEqual(describeChanges(base, { ...theirs, locationId: null }, names), [
	'Von: 09:00 statt 08:00',
	'Ort: – statt O1',
	'Ausgetragen: P2',
	'Eingetragen: P4 (fährt)'
]);
const lead = (on: boolean): ItemState => ({
	...base,
	people: [{ id: 7, driver: false, responsible: on }]
});
assert.deepEqual(describeChanges(lead(false), lead(true), names), ['P7: jetzt verantwortlich']);
assert.deepEqual(describeChanges(lead(true), lead(false), names), [
	'P7: nicht mehr verantwortlich'
]);
assert.equal(sameState(lead(false), lead(true)), false, 'Verantwortlich ist eine Änderung');
console.log('item-state ok');
