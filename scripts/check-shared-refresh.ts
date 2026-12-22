// Selbsttest: gleichzeitige Anfragen lösen ein Refresh-Token nur einmal ein. bun scripts/check-shared-refresh.ts
import assert from 'node:assert/strict';
import { shareRefresh } from '../src/api/services/sharedRefresh';

let calls = 0;
let refreshed = true;
const process = shareRefresh(async (_: { access_token?: string; refresh_token?: string }) => {
	calls++;
	await new Promise((r) => setTimeout(r, 5));
	if (_.access_token === 'kaputt') throw new Error('abgelehnt');
	return { refreshed, n: calls };
}, 40);
const a = { access_token: 'a', refresh_token: 'r' };

const results = await Promise.all([process(a), process(a), process(a)]);
assert.equal(calls, 1, 'gleichzeitig: einmal eingelöst');
assert.deepEqual(new Set(results.map((r) => r.n)), new Set([1]));
await process(a);
assert.equal(calls, 1, 'Nachzügler mit alten Cookies bekommen dasselbe Ergebnis');
await process({ access_token: 'b', refresh_token: 'andere' });
assert.equal(calls, 2, 'andere Sitzung: eigenes Einlösen');
await new Promise((r) => setTimeout(r, 60));
await process(a);
assert.equal(calls, 3, 'danach vergessen');

refreshed = false;
const valid = { access_token: 'c', refresh_token: 'r' };
await process(valid);
await process(valid);
assert.equal(calls, 5, 'ohne Einlösen wird jede Anfrage neu geprüft');
await process({ access_token: 'c' });
await process({ access_token: 'c' });
assert.equal(calls, 7, 'ohne Refresh-Token nichts teilen');
const broken = { access_token: 'kaputt', refresh_token: 'r' };
await assert.rejects(Promise.all([process(broken), process(broken)]));
await assert.rejects(process(broken));
assert.equal(calls, 9, 'Fehler werden nicht behalten');
console.log('shared-refresh ok');
