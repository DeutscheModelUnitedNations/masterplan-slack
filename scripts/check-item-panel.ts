// Selbsttest für die Logik des Programmpunkt-Dialogs (#lib/itemPanel): bun scripts/check-item-panel.ts
import assert from 'node:assert/strict';
import { indexLocations } from '../src/lib/locations';
import {
	busyAt,
	placesAt,
	splitChanges,
	splitSiblings,
	suggestVehicle,
	vehicleNote,
	type TripDraft
} from '../src/lib/itemPanel';
import type { ItemState } from '../src/lib/itemState';
import type { VehicleTrip } from '../src/lib/shuttles';
import type { ScheduleItem, Vehicle } from '../src/lib/types';

const index = indexLocations([
	{ id: 1, name: 'Hotel', parentId: null, lat: null, lng: null },
	{ id: 2, name: 'Landtag', parentId: null, lat: null, lng: null },
	{ id: 3, name: 'Plenarsaal', parentId: 2, lat: null, lng: null }
]);
const v = (id: number, seats: number, rental: Partial<Vehicle> = {}): Vehicle => ({
	id,
	eventId: 1,
	name: `V${id}`,
	seats,
	plate: null,
	availableFrom: null,
	availableUntil: null,
	icon: 'van',
	...rental
});
const trip = (o: Partial<VehicleTrip> & { id: number; vehicleId: number }): VehicleTrip => ({
	date: '2091-01-01',
	time: '08:00',
	endTime: '08:30',
	fromLocationId: 1,
	locationId: 2,
	title: `Fahrt ${o.id}`,
	...o
});
const draft: TripDraft = {
	id: null,
	date: '2091-01-01',
	time: '10:00',
	endTime: '10:30',
	fromLocationId: 2
};

// Fahrzeug 1 steht im Landtag (Ziel der 8-Uhr-Fahrt), 2 im Hotel, 3 ist um 10 Uhr unterwegs, 4 erst ab 12 Uhr gemietet
const trips = [
	trip({ id: 1, vehicleId: 1 }),
	trip({ id: 2, vehicleId: 2, locationId: 1 }),
	trip({ id: 3, vehicleId: 3, time: '09:50', endTime: '10:20' })
];
const vs = [v(1, 9), v(2, 5), v(3, 50), v(4, 3, { availableFrom: '2091-01-01T12:00' })];
const note = (id: number) =>
	vehicleNote(
		vs.find((x) => x.id === id)!,
		trips,
		draft,
		index
	);
assert.ok(note(1).atStart && note(1).at == null, 'steht am Start (Plenarsaal liegt im Landtag)');
assert.equal(note(2).at, 1, 'steht im Hotel');
assert.equal(note(3).busy?.id, 3, 'zeitgleich unterwegs');
assert.equal(note(4).out, 'from', 'noch nicht gemietet');
assert.equal(
	suggestVehicle(vs, trips, draft, 4, null, index)?.v.id,
	1,
	'Vorschlag: am Start, frei, genug Plätze'
);
assert.equal(suggestVehicle(vs, trips, draft, 12, null, index), null, 'zu viele: kein passendes');
assert.equal(suggestVehicle(vs, trips, draft, 4, 1, index), null, 'schon gewählt');
assert.equal(
	suggestVehicle(vs, trips, draft, 4, 2, index)?.v.id,
	1,
	'gewähltes steht woanders: Vorschlag'
);

// Wer ist laut Plan zu Beginn wo?
const shuttle = {
	id: 9,
	time: '09:00',
	endTime: '09:20',
	fromLocationId: 1,
	locationId: 3,
	personIds: [10],
	missedIds: [],
	departedAt: null,
	arrivedAt: null
} as unknown as ScheduleItem;
const plan = {
	starts: new Map<number, number | null>([
		[10, 1],
		[11, 1],
		[12, null]
	]),
	shuttles: [shuttle]
};
const at = placesAt(
	plan,
	[10, 11, 12],
	{ itemId: null, target: 2, time: '10:00', shuttle: false },
	index
);
assert.deepEqual(at.here, [10], 'nach dem Shuttle im Landtag (Unterort zählt)');
assert.deepEqual([...at.elsewhere], [[11, 1]], 'im Hotel geblieben; ohne Startort: unbekannt');
assert.deepEqual(
	placesAt(plan, [10], { itemId: null, target: 2, time: null, shuttle: false }, index).here,
	[],
	'ohne Uhrzeit nichts'
);

// Teilfahrten und was übernommen werden kann
const part = (id: number, time: string) => ({ id, time, splitId: 7 }) as ScheduleItem;
const { siblings, no } = splitSiblings(
	[part(5, '09:00'), part(4, '08:00'), part(6, '08:00'), { id: 8, splitId: null } as ScheduleItem],
	part(6, '08:00')
);
assert.deepEqual([siblings.map((s) => s.id), no], [[4, 5], 2], 'nach Uhrzeit, dann id');
const state = (o: Partial<ItemState>): ItemState =>
	({
		dayId: 1,
		time: '08:00',
		endTime: null,
		timeNote: null,
		title: 'Hin (1/2)',
		locationId: 2,
		fromLocationId: 1,
		shuttleDetail: 'all',
		vehicleId: 1,
		teamInfo: false,
		info: false,
		chore: false,
		needed: null,
		people: [],
		...o
	}) as ItemState;
const c = splitChanges(state({}), state({ time: '08:15', title: 'Hin (2/2)', locationId: 3 }));
assert.deepEqual(
	[c.fields, c.shift],
	[['route', 'time'], 15],
	'Nummer im Titel zählt nicht als Änderung'
);
assert.deepEqual(
	splitChanges(state({}), state({ vehicleId: 2 })).fields,
	[],
	'Fahrzeug wird nicht übernommen'
);
// „Von“ und „Bis“ je für sich
{
	const times = (a: [string, string | null], b: [string, string | null]) => {
		const s = splitChanges(
			state({ time: a[0], endTime: a[1] }),
			state({ time: b[0], endTime: b[1] })
		);
		return [s.shift, s.endShift, s.labels.join()];
	};
	assert.deepEqual(times(['08:00', '09:00'], ['08:15', '09:15']), [15, 15, 'Uhrzeit (+15 Min.)']);
	assert.deepEqual(times(['08:00', '09:00'], ['08:00', '09:30']), [0, 30, '„Bis“ (+30 Min.)']);
	assert.deepEqual(times(['08:00', '09:00'], ['07:45', '09:00']), [-15, 0, '„Von“ (−15 Min.)']);
	assert.deepEqual(times(['23:00', '23:50'], ['23:00', '00:10']), [0, 20, '„Bis“ (+20 Min.)']);
	assert.deepEqual(times(['01:00', '02:00'], ['15:00', '16:00']), [
		840,
		840,
		'Uhrzeit (+840 Min.)'
	]);
	assert.deepEqual(times(['08:00', null], ['08:10', null]), [10, 10, 'Uhrzeit (+10 Min.)']);
	assert.deepEqual(times(['08:00', null], ['08:00', '09:00']), [0, 0, '']);
}

// Belegt: gleiche Zeit zählt, Hinweise und der Punkt selbst nicht, zwei Fahrten schon
{
	const at = (o: Partial<ScheduleItem>) =>
		({
			time: '10:00',
			endTime: '11:00',
			info: false,
			fromLocationId: null,
			personIds: [1],
			...o
		}) as ScheduleItem;
	const self = at({ id: 1 });
	const ids = (s: ScheduleItem, list: ScheduleItem[]) =>
		(busyAt(s, list).get(1) ?? []).map((i) => i.id);
	assert.deepEqual(
		ids(self, [
			self,
			at({ id: 3, time: '10:30' }),
			at({ id: 2, time: '09:30', endTime: '10:15' }),
			at({ id: 4, time: '11:00', endTime: '12:00' }),
			at({ id: 5, info: true }),
			at({ id: 6, fromLocationId: 1 })
		]),
		[2, 6, 3]
	);
	assert.deepEqual(ids(at({ id: 7, fromLocationId: 1 }), [at({ id: 6, fromLocationId: 2 })]), [6]);
	assert.equal(busyAt(at({ id: 1, info: true }), [at({ id: 2 })]).size, 0);
}

console.log('item-panel ok');
