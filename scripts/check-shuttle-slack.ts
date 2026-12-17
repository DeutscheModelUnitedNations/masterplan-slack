// Selbsttest für die Slack-Nachrichten zu Fahrten: bun scripts/check-shuttle-slack.ts
import assert from 'node:assert/strict';
import { absoluteMinutes, canTest, dueKinds, peopleChanges, peopleModal, renderTrip } from '../src/lib/shuttleSlack';

type Trip = Parameters<typeof dueKinds>[0];
const trip = (o: Partial<Trip> = {}): Trip => ({
	id: 1, time: '23:50', endTime: '00:20', timeNote: null, title: 'Shuttle', locationLabel: 'Hotel → <Landtag>', shuttleDetail: 'all', location: null,
	personIds: [1, 2], driverIds: [1], missedIds: [], addedIds: [], departedAt: null, arrivedAt: null, ...o
});
const D = '2026-03-08';
const at = (m: number) => absoluteMinutes(D, 23 * 60 + 50) + m; // Minuten nach der Abfahrt
const due = (m: number, o: Partial<Trip> = {}, lead = 10, late = 10) => dueKinds(trip(o), D, at(m), lead, late);
const gone = { departedAt: new Date() };

assert.deepEqual(due(-11), []);
assert.deepEqual(due(-10), ['trip']);
assert.deepEqual(due(9), ['trip']);
assert.deepEqual(due(10), ['late_departure'], 'auch nach Mitternacht');
assert.deepEqual(due(70), [], 'alte Fahrten lösen nichts aus');
assert.deepEqual(due(0, {}, 10, 0), ['trip'], 'Schwelle 0: erst die Nachricht, dann die Erinnerung');
assert.deepEqual(due(39, gone), []);
assert.deepEqual(due(40, gone), ['late_arrival']);
assert.deepEqual(due(40, { ...gone, endTime: null }), []);
assert.deepEqual(due(40, { ...gone, arrivedAt: new Date() }), []);
assert.deepEqual(due(0, { time: null }), []);

assert.deepEqual((['trip', 'late_departure', 'late_arrival'] as const).map((k) => [canTest(trip(), k), canTest(trip(gone), k), canTest(trip({ ...gone, arrivedAt: new Date() }), k)]), [[true, true, true], [true, false, false], [false, true, false]]);

const show = (o: Partial<Trip>, personId: number | null) =>
	JSON.stringify(renderTrip(trip(o), { personId, kind: 'trip', nameOf: (id) => `P${id}`, clock: () => '12:00', departedBy: '<!channel>' }));
assert.ok(show({}, 1).includes('Losgefahren') && show({}, 1).includes('Mitfahrende ändern'));
assert.ok(!show({}, 2).includes('Mitfahrende ändern') && show({ driverIds: [] }, 2).includes('Mitfahrende ändern'));
assert.ok(show(gone, 2).includes('Angekommen') && !show(gone, 2).includes('Losgefahren'));
assert.ok(!show(gone, 2).includes('<!channel>') && !show({}, 2).includes('<Landtag>'), 'Steuerzeichen maskiert');
assert.ok(!show({ ...gone, arrivedAt: new Date() }, 1).includes('"actions"'));
assert.ok(show({}, 9).includes('nicht mehr eingeteilt') && !show({}, 9).includes('"actions"'));

const place = { id: 1, eventId: 1, name: 'Landtag', scope: 'event' as const, lat: 54.33, lng: 10.15, address: 'Düsternbrooker Weg 70', parentId: null };
assert.ok(show({ location: place }, 2).includes('destination=54.33,10.15') && show({ location: place }, 2).includes('Düsternbrooker Weg 70'));
assert.ok(show({ location: { ...place, lat: null, lng: null } }, 2).includes('destination=D%C3%BCsternbrooker%20Weg%2070'), 'ohne Koordinate über die Adresse');
assert.ok(!show({}, 2).includes('Route starten') && !show({ location: place, ...gone, arrivedAt: new Date() }, 2).includes('Route starten'));

// Slack lehnt mehr als 100 Optionen je Gruppe und unbekannte Vorauswahl ab.
const roster = Array.from({ length: 250 }, (_, i) => ({ id: i + 1, name: `P${i + 1}`, busy: i % 50 === 2 ? '08:00 Hotel → Landtag' : null, place: (['here', 'away', 'unknown'] as const)[i % 3] }));
const modal = JSON.parse(JSON.stringify(peopleModal(trip({ personIds: [1, 2, 3], addedIds: [3], missedIds: [2] }), roster)));
const [missed, added] = modal.blocks.slice(1).map((b: any) => b.element);
assert.deepEqual(missed.initial_options.map((o: any) => o.value), ['2']);
assert.deepEqual(added.initial_options.map((o: any) => o.value), ['3']);
assert.ok(added.option_groups.every((g: any) => g.options.length <= 100));
assert.equal(added.option_groups.flatMap((g: any) => g.options).length, 248);
assert.deepEqual([...new Set(added.option_groups.map((g: any) => g.label.text))], ['An deinem Ort', 'An einem anderen Ort', 'Zur gleichen Zeit schon in einem anderen Shuttle']);
assert.ok(added.option_groups.some((g: any) => g.label.text === 'An einem anderen Ort' && g.options.some((o: any) => o.text.text === 'P6 (Ort unbekannt)')));

assert.deepEqual(peopleChanges({ item: 1, missed: [1], added: [3] }, { missed: [2], added: [3, 4] }), { missed: [2], present: [1], added: [4], removed: [] });
console.log('shuttle-slack ok');
