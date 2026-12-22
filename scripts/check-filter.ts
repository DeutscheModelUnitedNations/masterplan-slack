// Selbsttest für den Filter in der URL (#lib/filter): bun scripts/check-filter.ts
import assert from 'node:assert/strict';
import { matchesItem, parseFilter, selectionOf } from '../src/lib/filter';
import type { Location } from '../src/lib/types';

assert.deepEqual(parseFilter('p12.g3.p12.x9.o.f2'), ['p12', 'g3', 'f2']);
assert.deepEqual(parseFilter(null), []);

const loc = (id: number, parentId: number | null) => ({ id, parentId, name: `O${id}` }) as Location;
const locations = [loc(1, null), loc(2, 1), loc(3, null)];
const groups = [{ id: 3, personIds: [7, 8] }];
const item = (personIds: number[], locationId: number | null, vehicleId: number | null = null) => ({
	personIds,
	locationId,
	fromLocationId: null as number | null,
	vehicleId
});
const hit = (filter: string, i: ReturnType<typeof item>) =>
	matchesItem(selectionOf(parseFilter(filter), groups, locations), i);

assert(hit('', item([], null)), 'ohne Filter passt alles');
// Personen und Gruppen ergänzen sich
assert(hit('p1.g3', item([8], null)) && hit('p1.g3', item([1], null)));
assert(!hit('p1.g3', item([2], null)));
// Eine leere oder gelöschte Gruppe zeigt niemanden, nicht alle
assert(!hit('g99', item([1], null)));
// Ort samt Unterorten, auch als Start einer Fahrt
assert(hit('o1', item([1], 2)) && !hit('o2', item([1], 1)));
assert(hit('o1', { ...item([1], 3), fromLocationId: 2 }));
// Person und Ort schränken zusammen ein
assert(hit('p1.o1', item([1], 1)) && !hit('p1.o1', item([2], 1)) && !hit('p1.o1', item([1], 3)));
assert(hit('f2', item([1], 1, 2)) && !hit('f2', item([1], 1)));
console.log('check-filter: ok');
