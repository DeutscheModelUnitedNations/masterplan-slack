// Selbsttest der Checkliste vor dem Versand: bun scripts/check-send-checks.ts
import assert from 'node:assert/strict';
import type { Warning } from '../src/lib/positions';
import { sendChecks } from '../src/lib/sendChecks';
import type { Person, ScheduleItem } from '../src/lib/types';

const person = (id: number, o: Partial<Person> = {}) =>
	({ id, name: `P${id}`, email: `p${id}@example.invalid`, presences: [], ...o }) as Person;
const item = (id: number, o: Partial<ScheduleItem> = {}) =>
	({ id, title: `T${id}`, time: '10:00', personIds: [], driverIds: [], ...o }) as ScheduleItem;
const warning = (kind: Warning['kind'], itemId: number): Warning => ({
	key: `${kind}:${itemId}`,
	kind,
	personId: null,
	itemId,
	text: '',
	parts: ['']
});
const day = { date: '2091-01-01', planning: false };
const titles = (...args: Parameters<typeof sendChecks>) => sendChecks(...args).map((c) => c.title);

assert.deepEqual(titles(day, [item(1, { personIds: [1] })], [person(1)], []), []);
assert.deepEqual(titles({ ...day, planning: true }, [], [person(1)], []), [
	'Der Tag ist im Planungsmodus',
	'Der Tag hat noch keine Programmpunkte'
]);

const found = sendChecks(
	day,
	[
		item(1, { personIds: [1, 2, 3], fromLocationId: 1 }),
		item(2, { personIds: [1], driverIds: [1], fromLocationId: 1 })
	],
	[
		person(1),
		person(2, { email: null }),
		// Gespeichertes Slack-Konto: kommt an
		person(3, { email: null, slackId: 'U3' }),
		person(4),
		// An dem Tag nicht da
		person(5, { presences: [{ from: '2091-01-02 00:00', to: '2091-01-03 00:00' }] })
	],
	[warning('overbooked', 1), warning('chain', 1), warning('chain', 2)]
);
assert.deepEqual(
	found.map((c) => [c.title, c.urgent, c.details]),
	[
		['Eine wichtige Warnung', true, ['Zu wenig Plätze (1)']],
		['Eine Fahrt ohne Fahrer*in', true, ['10:00 T1']],
		['Eine Person ohne E-Mail', true, ['P2']],
		['2 Warnungen zum Prüfen', false, ['Shuttle startet woanders (2)']],
		['Eine Person mit leerem Tag', false, ['P4']]
	]
);
console.log('send-checks ok');
