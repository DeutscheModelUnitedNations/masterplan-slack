// Selbsttest für die Slack-Zuordnung: bun scripts/check-matching.ts
import assert from 'node:assert/strict';
import { normalizeName, slackMatch } from '../src/lib/matching';

const user = (id: string, realName: string) => ({ id, realName, label: realName });
const users = [
	user('U1', 'Anna Berger'),
	user('U2', 'Anna Berger'),
	user('U3', 'Ben Klein'),
	user('U4', 'Maxi Muster')
];
const byEmail = new Map([
	['anna@x.test', 'U2'],
	['ben@x.test', 'U4']
]);
assert.equal(normalizeName('Işıl Sørensen'), 'isil sorensen', 'ı und ø bleiben im Namen');
const run = (name: string, email: string | null) => {
	const m = slackMatch({ name, email }, users, byEmail);
	return [m.user?.id, m.by, m.quality];
};
assert.deepEqual(run('Anna Berger', 'anna@x.test'), ['U2', 'email', 'good'], 'E-Mail geht vor');
assert.deepEqual(
	run('Ben Klein', 'ben@x.test'),
	['U4', 'email', 'weak'],
	'Name weicht stark ab: Warnung, E-Mail bleibt'
);
assert.deepEqual(
	run('Ben Klein', 'neu@x.test'),
	['U3', 'name', 'good'],
	'E-Mail nicht in Slack: Name'
);
assert.deepEqual(run('Anna Berger', null), ['U1', 'name', 'weak'], 'Name doppelt: unsicher');
assert.equal(slackMatch({ name: 'A', email: null }, [], byEmail).user, null);
console.log('matching ok');
