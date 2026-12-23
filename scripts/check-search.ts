// Selbsttest für die Suche über alles: bun scripts/check-search.ts
import assert from 'node:assert/strict';
import { search, type Entry } from '../src/lib/search';

const e = (name: string, note = '', more = ''): Entry => ({
	kind: 'item',
	id: 1,
	name,
	note,
	more,
	href: ''
});
const all = [
	e('Abendessen spülen', 'Freitag, 20:00'),
	e('Spülen', 'Samstag, 13:00', 'Küche'),
	e('Lena Lärche'),
	e('Plenum', 'Samstag, 09:00', 'Landtag, Plenarsaal')
];
const names = (q: string) => search(all, q).map((x) => x.name);

assert.deepEqual(names('  '), [], 'leer findet nichts');
assert.deepEqual(
	names('spul'),
	['Spülen', 'Abendessen spülen'],
	'Namensanfang zuerst, ohne Umlaute'
);
assert.deepEqual(names('SPÜLEN samstag'), ['Spülen'], 'jedes Wort muss vorkommen, auch im Tag');
assert.deepEqual(names('landtag'), ['Plenum'], 'über den Ort');
assert.deepEqual(names('larche'), ['Lena Lärche']);
assert.equal(search([e('Weiße Straße')], 'strasse').length, 1, 'ß wie ss');
assert.deepEqual(names('xyz'), []);
console.log('ok search');
