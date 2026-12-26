// Selbsttest für „Nur Änderungen“ im Slack-Versand: bun scripts/check-plan-changes.ts
import assert from 'node:assert/strict';
import { parsePlan, planChanges, type PlanRow } from '../src/lib/planChanges';

const row = (id: number, o: Partial<PlanRow> = {}): PlanRow => ({
	id,
	time: '08:00',
	title: `Punkt ${id}`,
	location: 'Landtag',
	drivers: '',
	...o
});
const plan = [row(1), row(2, { time: '09:00' })];

assert.equal(planChanges(plan, plan), '');
assert.equal(planChanges(plan, [...plan].reverse()), '', 'Reihenfolge ist keine Änderung');
assert.equal(
	planChanges(
		plan,
		plan.map((r) => ({ ...r, id: r.id + 100 }))
	),
	'',
	'neu importiert, gleicher Inhalt'
);
assert.equal(
	planChanges(plan, [row(101, { time: '08:30', title: 'Punkt 1' }), plan[1]]).split('\n')[0],
	'✏️ Geändert: 08:30 · Punkt 1 · Landtag',
	'neu importiert und verschoben'
);
assert.equal(
	planChanges(plan, [row(1, { time: '08:30', location: '' }), plan[1]]),
	'✏️ Geändert: 08:30 · Punkt 1\n    Uhrzeit: 08:30 statt 08:00\n    Ort: – statt Landtag'
);
assert.equal(
	planChanges(plan, [plan[0], row(3)]),
	'🆕 Neu: 08:00 · Punkt 3 · Landtag\n❌ Entfällt: 09:00 · Punkt 2 · Landtag'
);
assert.ok(
	planChanges(plan, [])
		.split('\n')
		.every((l) => l.startsWith('❌ Entfällt'))
);
assert.ok(
	planChanges([row(1, { drivers: 'Anna' })], [row(1, { drivers: 'Ben' })]).includes(
		'Fahrer*innen: Ben statt Anna'
	)
);

assert.ok(
	planChanges([row(1)], [row(1, { responsible: 'Alma Ahorn, Bruno Birke' })]).includes(
		'Verantwortlich: Alma Ahorn, Bruno Birke statt –'
	),
	'neue Verantwortliche sind eine Änderung'
);
// Stände von vor „Verantwortlich“ haben das Feld nicht: keine Änderung, solange niemand verantwortlich ist.
assert.equal(
	planChanges(
		plan,
		plan.map((r) => ({ ...r, responsible: '' }))
	),
	''
);

assert.deepEqual(
	parsePlan(JSON.stringify(plan)),
	plan.map((r) => ({ ...r, responsible: '' }))
);
for (const bad of [
	'',
	'{}',
	'[1]',
	'[null]',
	'[{"id":1}]',
	JSON.stringify([{ ...row(1), time: 5 }]),
	JSON.stringify([{ ...row(1), responsible: 5 }])
])
	assert.equal(parsePlan(bad), null, bad);
console.log('plan-changes ok');
