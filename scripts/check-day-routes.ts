// Selbsttest für die Tagesansichten im Lagebild (#lib/dayRoutes): bun scripts/check-day-routes.ts
import assert from 'node:assert/strict';
import { inAll, routeColumns, stopsIn, vehicleDay } from '../src/lib/dayRoutes';
import type { VehicleTrip } from '../src/lib/shuttles';

assert.deepEqual(inAll([]), []);
assert.deepEqual(inAll([[1, 2, 3]]), [1, 2, 3]);
assert.deepEqual(
	inAll([
		[1, 2, 3],
		[3, 1],
		[4, 3, 1]
	]),
	[1, 3]
);
assert.deepEqual(inAll([[1], [2]]), []);

// Jeder Weg liest sich in den Spalten von links nach rechts, auch mit Rückkehr und Gegenrichtung
const routes = [[1, 2, 1], [3, 2, 1], [2, 1, 2], [4], [1, 4, 1]];
const columns = routeColumns(routes);
for (const r of routes) {
	const stops = stopsIn(columns, r);
	assert.deepEqual(
		stops.map((c) => columns[c]),
		r
	);
	assert.ok(stops.every((c, i) => i === 0 || c > stops[i - 1]));
}
assert.deepEqual(routeColumns([[1, 2, 1]]), [1, 2, 1]);
assert.deepEqual(
	routeColumns([
		[1, 2, 3],
		[1, 3]
	]),
	[1, 2, 3]
);
assert.deepEqual(routeColumns([]), []);

const trip = (
	id: number,
	date: string,
	time: string | null,
	end: string | null,
	a: number,
	b: number
) =>
	({
		id,
		vehicleId: 1,
		date,
		time,
		endTime: end,
		fromLocationId: a,
		locationId: b,
		title: ''
	}) as VehicleTrip;
const trips = [
	trip(3, '2091-01-02', '12:00', '12:30', 5, 6),
	trip(1, '2091-01-01', '20:00', '21:00', 5, 7),
	trip(2, '2091-01-02', '09:00', null, 7, 8),
	trip(4, '2091-01-02', null, null, 6, 9)
];
const day = vehicleDay(trips, 1, '2091-01-02');
// Vom Vortag am Ort 7; nach der Fahrt in 8, die nächste startet in 5: Leerfahrt fehlt
assert.deepEqual(day.stands, [
	{ from: 0, to: 540, at: 7 },
	{ from: 540, to: 720, at: 8 },
	{ from: 750, to: 1440, at: 6 }
]);
assert.deepEqual(day.jumps, [{ minutes: 720, from: 8, to: 5 }]);
// Raum im selben Haus: keine Leerfahrt nötig
assert.deepEqual(vehicleDay(trips, 1, '2091-01-02', (a, b) => a === b || a + b === 13).jumps, []);
assert.deepEqual(
	day.drives.map((d) => d.trip.id),
	[2, 3]
);
// Ohne Fahrt an dem Tag steht es, wo es zuletzt ankam; ohne jede Fahrt unbekannt
assert.deepEqual(vehicleDay(trips, 1, '2091-01-03').stands, [{ from: 0, to: 1440, at: 6 }]);
assert.deepEqual(vehicleDay(trips, 2, '2091-01-02').stands, [{ from: 0, to: 1440, at: null }]);
// Über Mitternacht: danach steht es an dem Tag nirgends mehr
assert.equal(
	vehicleDay([trip(1, '2091-01-01', '23:50', '00:20', 1, 2)], 1, '2091-01-01').stands.length,
	1
);
console.log('check-day-routes: ok');
