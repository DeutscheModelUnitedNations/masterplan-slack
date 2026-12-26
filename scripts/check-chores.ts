// Selbsttest der Aufgaben (zählen und vorschlagen): node --experimental-strip-types scripts/check-chores.ts
import assert from 'node:assert/strict';
import { choresByPerson, suggestPeople, type Chore } from '../src/lib/chores.ts';
import type { Availability } from '../src/lib/presence.ts';
import type { Person } from '../src/lib/types.ts';

const chore = (id: number, personIds: number[]) => ({ id, personIds }) as Chore;
const by = choresByPerson([chore(1, [1, 2]), chore(2, [1]), chore(3, [3])]);
assert.deepEqual(
	[1, 2, 3, 4].map((p) => by.get(p)?.length ?? 0),
	[2, 1, 1, 0]
);
assert.equal(choresByPerson([chore(1, [1])], 1).size, 0, 'der offene Punkt zählt nicht mit');

const people = [1, 2, 3, 4, 5, 6].map((id) => ({ id }) as Person);
const suggest = (n: number, selected: number[] = []) =>
	suggestPeople(people, n, {
		selected: new Set(selected),
		count: (id) => by.get(id)?.length ?? 0,
		availability: (p) => (({ 5: 'away', 6: 'partly' })[p.id] ?? 'here') as Availability,
		busy: (p) => (p.id === 3 ? '10:00 Plenum' : '')
	}).map((p) => p.id);
assert.deepEqual(suggest(2), [4, 2], 'wenigste Aufgaben zuerst');
assert.deepEqual(suggest(10), [4, 2, 1], 'ohne Belegte, Abwesende und nur teilweise Anwesende');
assert.deepEqual(suggest(1, [4]), [2], 'schon Eingeteilte nicht noch einmal');
assert.deepEqual(suggest(0), []);
console.log('chores ok');
