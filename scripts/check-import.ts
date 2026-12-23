// Selbsttest für die Tabellen-Erkennung: bun scripts/check-import.ts
import assert from 'node:assert/strict';
import {
	guessDayMapping,
	parseDaySheet,
	parseTimeRange,
	personColumns,
	type RawSheet
} from '../src/lib/import';

const parse = (sheet: RawSheet) => parseDaySheet(sheet, guessDayMapping(sheet), []).day;

const trips: RawSheet = {
	name: 'Tag 1',
	rows: [
		[
			'Uhrzeit',
			'Bis',
			'Programmpunkt',
			'Startort',
			'Ort',
			'Fahrt-Details',
			'Tagesname',
			'Anna',
			'Sümeyye',
			'Summe'
		],
		[
			'08:00',
			'08:30',
			'Abfahrt',
			'Hotel',
			'Haus › Saal',
			'line',
			'Tag 1: Anreise / Registrierung',
			'F',
			'1',
			'2'
		],
		['22:00', '24:00', 'Party', '', 'Saal', '', '', 'F', '1', '1'],
		['24:00', '', 'Abbau', '', '', '', '', '1', '', '1'],
		['10:00', '', 'Empfang', '', 'Saal', '', '', 'V', '1', '2'],
		['11:00', '', 'Rückfahrt', 'Saal', 'Hotel', '', '', 'V', '', '1']
	]
};
const day = parse(trips);
{
	const head = ['Uhrzeit', 'Programmpunkt', 'Startort', 'Ort', 'Fahrzeug', 'Anna'];
	const rows = [
		head,
		['08:00', 'Ab', 'A', 'B', 'Bus 1', '1'],
		['09:00', 'Rede', '', 'B', 'Bus 1', '1']
	];
	const { hasVehicle, items } = parse({ name: 'Tag 1', rows });
	assert.equal(hasVehicle, true);
	assert.deepEqual(
		items.map((i) => i.vehicle),
		['Bus 1', null],
		'Fahrzeug nur bei Fahrten'
	);
	assert.equal(day.hasVehicle, false);
}
assert.equal(day.label, 'Tag 1: Anreise / Registrierung');
assert.equal(day.hasFrom, true);
assert.deepEqual(
	personColumns(trips, guessDayMapping(trips)).map((p) => p.name),
	['Anna', 'Sümeyye']
);
const [trip, party, late, reception, back] = day.items;
assert.deepEqual(
	[reception.people, reception.responsible],
	[['Anna', 'Sümeyye'], ['Anna']],
	'„V“: verantwortlich und eingeteilt'
);
assert.deepEqual([back.people, back.responsible], [[], []], '„V“ zählt nicht bei Fahrten');
assert.deepEqual(
	[trip.from, trip.location, trip.shuttleDetail, trip.people, trip.drivers],
	['Hotel', 'Haus › Saal', 'line', ['Anna', 'Sümeyye'], ['Anna']]
);
assert.deepEqual(
	[party.endTime, party.people, party.drivers],
	['00:00', ['Sümeyye'], []],
	'„F“ zählt nur bei Fahrten'
);
assert.deepEqual([late.time, late.timeNote], [null, '24:00']);

assert.equal(
	parse({
		name: 'Alt',
		rows: [
			['Uhrzeit', 'Programmpunkt', 'Ort', 'Anna'],
			['9-10 Uhr', 'Sitzung', 'Saal', 'x']
		]
	}).hasFrom,
	false
);
const blank = guessDayMapping({
	name: 'Samstag',
	rows: [
		['', 'bis', 'Task', 'Anna'],
		['6.40', '7.00', 'Frühstück', 'x']
	]
});
assert.deepEqual(
	[blank.columns.time, blank.columns.endTime, blank.columns.title],
	[0, 1, 2],
	'Leere Kopfzelle vor „bis“ ist die Uhrzeit, „Task“ der Titel'
);
assert.deepEqual(parseTimeRange('22:00 - 24:30'), {
	time: '22:00',
	endTime: null,
	note: '22:00 - 24:30'
});
assert.deepEqual(parseTimeRange('09:00 - 10:30'), { time: '09:00', endTime: '10:30', note: null });
console.log('import ok');
