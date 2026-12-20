// Selbsttest des Slack-Imports: bun scripts/check-slack-import.ts
import assert from 'node:assert/strict';
import { dmunEmail, planImport, type SlackMember } from '../src/lib/slackImport.ts';

assert.equal(dmunEmail('Alma.Ahorn@Example.invalid'), 'alma.ahorn@dmun.de');
assert.equal(dmunEmail('b.birke@dmun.de'), 'b.birke@dmun.de');
assert.equal(dmunEmail('a@b@c.de'), 'a@b@dmun.de', 'nur die Domain hinter dem letzten @');
assert.equal(dmunEmail(''), null);
assert.equal(dmunEmail('ohne-at'), null);
assert.equal(dmunEmail(null), null);

const m = (id: string, name: string, email: string | null, extra: Partial<SlackMember> = {}) =>
	[id, { id, name, email, bot: false, deleted: false, ...extra }] as const;
const directory = new Map<string, SlackMember>([
	m('U1', 'Alma Ahorn', 'alma.ahorn@example.invalid'),
	m('U2', 'Bruno Birke', 'b.birke@dmun.de'),
	m('U3', 'Ella Esche', 'ella@example.invalid'),
	m('U4', 'Kim Kastanie', null),
	m('U5', 'Agenda', null, { bot: true }),
	m('U6', 'Erik Erle', 'erik@example.invalid', { deleted: true }),
	m('U7', 'Alma  Ahorn', 'other@example.invalid'),
	m('U8', 'Zoe Zeder', 'ella@example.invalid'),
	m('U9', 'Luca Linde', 'luca@example.invalid')
]);
const people = [
	{ id: 1, name: 'Bruno Birke', email: 'b.birke@dmun.de', slackId: null, slackWorkspace: null },
	{ id: 2, name: 'Luca Linde', email: null, slackId: 'U9', slackWorkspace: 'MUN-SH' }
];
const rows = planImport(
	['U1', 'U2', 'U3', 'U4', 'U5', 'U6', 'U7', 'U8', 'U9', 'U1', 'UX'],
	directory,
	people,
	'MUN-SH'
);
const by = (id: string) => rows.find((r) => r.slackId === id)!;

assert.equal(rows.length, 10, 'doppelte Mitglieder-IDs zählen einmal');
assert.deepEqual(
	[by('U1').status, by('U1').email, by('U1').originalEmail],
	['new', 'alma.ahorn@dmun.de', 'alma.ahorn@example.invalid']
);
assert.deepEqual(
	[by('U2').status, by('U2').personId, by('U2').linkSlack],
	['existing', 1, true],
	'gleiche E-Mail: schon da, Slack wird verknüpft'
);
assert.deepEqual(
	[by('U9').status, by('U9').linkSlack, by('U9').note],
	['existing', false, 'Schon verknüpft']
);
assert.deepEqual([by('U4').status, by('U4').email], ['new', null]);
assert.equal(by('U5').note, 'Bot');
assert.equal(by('U6').note, 'Deaktiviert');
assert.equal(by('UX').note, 'Nicht in diesem Workspace');
assert.equal(by('U7').note, 'Name doppelt im Channel', 'Leerzeichen im Namen egal');
assert.deepEqual(
	[by('U8').status, by('U8').email, by('U8').note],
	['new', null, 'E-Mail doppelt, ohne E-Mail']
);
assert.deepEqual([rows[0].name, rows.at(-1)!.name], ['Agenda', 'Zoe Zeder'], 'nach Name sortiert');

console.log('slack-import ok');
