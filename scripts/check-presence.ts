// Selbsttest für Anwesenheiten: bun scripts/check-presence.ts
import assert from 'node:assert/strict';
import {
	availability,
	daySegments,
	fromRow,
	presenceChanges,
	presenceLabel,
	presencesFromText,
	presencesToText,
	presentAt,
	presentOn,
	readPresences,
	rowError,
	toRow
} from '../src/lib/presence';

const stay = [
	{ from: '2091-03-13 14:00', to: '2091-03-16 00:00' },
	{ from: '2091-03-17 09:00', to: '2091-03-17 12:00' }
];
const at = (date: string | null, time: string | null, end: string | null = null) =>
	availability(stay, date, time, end);
assert.equal(availability([], '2091-03-13', '08:00', null), 'here', 'ohne Eintrag immer da');
assert.equal(at(null, '08:00'), 'here', 'ohne Datum nicht zu sagen');
assert.deepEqual(
	[
		at('2091-03-13', '08:00', '10:00'),
		at('2091-03-13', '13:00', '15:00'),
		at('2091-03-13', '14:00', '15:00')
	],
	['away', 'partly', 'here']
);
assert.equal(at('2091-03-13', '12:00', '14:00'), 'away', 'endet genau bei der Ankunft');
assert.deepEqual(
	[at('2091-03-13', '13:59'), at('2091-03-13', '14:00'), at('2091-03-17', '12:00')],
	['away', 'here', 'here'],
	'ohne Ende zählt der Beginn'
);
assert.deepEqual(
	[at('2091-03-15', '23:00', '00:00'), at('2091-03-15', '23:00', '01:00')],
	['here', 'partly'],
	'über Mitternacht'
);
assert.deepEqual(
	[at('2091-03-13', null), at('2091-03-16', null)],
	['here', 'away'],
	'ohne Uhrzeit zählt der Tag'
);
assert.equal(at('2091-03-17', '08:00', '13:00'), 'partly', 'früher da und länger weg');
assert.equal(
	availability(
		[
			{ from: '2091-03-13 08:00', to: '2091-03-13 10:00' },
			{ from: '2091-03-13 10:00', to: '2091-03-13 12:00' }
		],
		'2091-03-13',
		'09:00',
		'11:00'
	),
	'here',
	'nahtlos'
);
assert.deepEqual(
	[
		presentOn(stay, '2091-03-16'),
		presentAt(stay, '2091-03-13', 839),
		presentAt(stay, '2091-03-13', 840),
		presentAt(stay, '2091-03-17', 720)
	],
	[false, false, true, false]
);
assert.deepEqual(presenceChanges(stay, '2091-03-17'), [540, 720]);
assert.deepEqual(
	[
		daySegments(stay, '2091-03-13'),
		daySegments(stay, '2091-03-15'),
		daySegments(stay, '2091-03-16'),
		daySegments([], '2091-03-16')
	],
	[[[840, 1440]], [[0, 1440]], [], [[0, 1440]]]
);

for (const p of stay) assert.deepEqual(fromRow(toRow(p)), p);
assert.deepEqual(toRow(stay[0]), {
	fromDate: '2091-03-13',
	fromTime: '14:00',
	toDate: '2091-03-15',
	toTime: ''
});
assert.equal(
	rowError({ fromDate: '2091-03-13', fromTime: '', toDate: '2091-03-13', toTime: '' }),
	'',
	'ein ganzer Tag'
);
assert.ok(
	rowError({ fromDate: '2091-03-13', fromTime: '10:00', toDate: '2091-03-13', toTime: '09:00' }) &&
		rowError({ fromDate: '2091-03-13', fromTime: '', toDate: '', toTime: '' })
);
assert.match(presenceLabel(stay[0]), /13\.03\. 14:00 bis .*15\.03\.$/);

assert.deepEqual(readPresences([...stay].reverse()), stay, 'sortiert');
for (const bad of [
	'x',
	[{}],
	[{ from: '2091-02-30 10:00', to: '2091-03-01 10:00' }],
	[{ from: '2091-03-02 10:00', to: '2091-03-01 10:00' }],
	[{ from: '2091-03-01 25:00', to: '2091-03-02 10:00' }]
])
	assert.equal(readPresences(bad), null);

assert.deepEqual(presencesFromText(presencesToText(stay)), stay, 'Export und Import');
assert.deepEqual(
	presencesFromText('13.3.2091 14:00 - 15.03.2091\n17.03.2091 9:00 – 17.03.2091 12:00'),
	stay
);
assert.deepEqual(presencesFromText('2091-03-13'), [
	{ from: '2091-03-13 00:00', to: '2091-03-14 00:00' }
]);
assert.equal(presencesFromText('ab Freitag'), null);
assert.deepEqual(presencesFromText(''), []);
console.log('presence ok');
