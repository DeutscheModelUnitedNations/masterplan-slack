// Selbsttest für sortierbare Tabellen (#lib/sort): bun scripts/check-sort.ts
import assert from 'node:assert/strict';
import { nextSort, sortRows } from '../src/lib/sort';

const id = <T>(v: T) => v;
assert.deepEqual(sortRows(['Zoe', 'Özlem', '', 'anna'], id, false), ['anna', 'Özlem', 'Zoe', '']);
assert.deepEqual(sortRows(['Zoe', null, 'anna'], id, true), ['Zoe', 'anna', null]);
assert.deepEqual(sortRows([10, 0, 9], id, true), [10, 9, 0]);
const tie = [
	{ n: 1, x: 'a' },
	{ n: 1, x: 'b' }
];
assert.deepEqual(
	sortRows(tie, (r) => r.n, true),
	tie
);
assert.deepEqual(nextSort({ by: 'name', desc: false }, 'name'), { by: 'name', desc: true });
assert.deepEqual(nextSort({ by: 'name', desc: true }, 'email'), { by: 'email', desc: false });
console.log('sort ok');
