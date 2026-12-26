// Selbsttest der Getränke-Abrechnung: node --experimental-strip-types scripts/check-drinks.ts
import assert from 'node:assert/strict';
import { billOf, billText, parsePrice, priceInput, type Drink } from '../src/lib/drinks.ts';

const prices: [string, number | null | undefined][] = [
	['1,50', 150],
	['1.5', 150],
	['2', 200],
	['2 €', 200],
	['0,05', 5],
	['', null],
	['1,234', undefined],
	['-1', undefined],
	['1e3', undefined],
	['zwei', undefined]
];
for (const [text, cents] of prices) assert.equal(parsePrice(text), cents, text);
for (const cents of [0, 5, 29, 150, 1999]) assert.equal(parsePrice(priceInput(cents)), cents);

const drink = (id: number, name: string, priceCents: number | null, free = false): Drink => ({
	id,
	name,
	priceCents,
	free,
	available: true
});
const drinks = [drink(1, 'Cola', 110), drink(2, 'Wasser', 500, true), drink(3, 'Bier', null)];
assert.deepEqual(
	billOf(drinks, { 1: 3, 2: 9 }),
	{ cents: 330, missing: [] },
	'kostenlos zählt nicht'
);
const open = billOf(drinks, { 1: 1, 3: 2 });
assert.deepEqual(
	[open.cents, open.missing.map((d) => d.id)],
	[110, [3]],
	'fehlender Preis gemeldet'
);
assert.equal(billOf(drinks, {}).missing.length, 0, 'ohne Striche fehlt kein Preis');
assert.equal(
	billText(drinks, [
		{ id: 1, name: 'Alma', counts: { 1: 3, 2: 1 } },
		{ id: 2, name: 'Bea', counts: { 2: 4 } }
	]).replace(/\u00a0/g, ' '),
	'Alma: 3,30 € (3× Cola)'
);
console.log('drinks ok');
