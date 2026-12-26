// Selbsttest für die Berechtigungslogik: node --experimental-strip-types scripts/check-permissions.ts
import assert from 'node:assert/strict';
import {
	can,
	canSeeEvent,
	canSomewhere,
	impersonatedAccess,
	isStaff,
	narrowAccess,
	NO_ACCESS,
	type Access
} from '../src/lib/permissions.ts';

const planner: Access = {
	globalAdmin: false,
	global: [],
	byEvent: { 1: ['schedule.edit', 'slack.send_live'] }
};
assert.ok(can(planner, 'schedule.edit', 1));
assert.ok(can(planner, 'schedule.read', 1), 'edit schließt read ein');
assert.ok(can(planner, 'slack.send_test', 1), 'send_live schließt send_test ein');
assert.ok(!can(planner, 'schedule.edit', 2), 'nur für die eigene Veranstaltung');
assert.ok(!can(planner, 'schedule.edit'), 'ohne eventId zählt nur global');
assert.ok(!can(planner, 'people.read', 1));
assert.ok(
	can({ ...planner, byEvent: { 1: ['shuttles.edit'] } }, 'shuttles.read', 1),
	'shuttles.edit schließt shuttles.read ein'
);
assert.ok(
	!can({ ...planner, byEvent: { 1: ['people.edit'] } }, 'people.plan', 1),
	'people.edit schließt people.plan nicht ein'
);
const seen = impersonatedAccess({
	globalAdmin: true,
	global: ['roles.manage', 'people.read'],
	byEvent: { 1: ['schedule.edit', 'slack.send_live', 'ai.use'] }
});
assert.deepEqual(
	[seen.globalAdmin, seen.global, seen.byEvent[1]],
	[false, ['people.read'], ['schedule.edit', 'slack.send_test']],
	'als andere Person: ohne echten Versand, Rollen und KI'
);
assert.ok(canSomewhere(planner, 'slack.send_test'));
assert.ok(canSeeEvent(planner, 1) && !canSeeEvent(planner, 2));
assert.ok(isStaff(planner) && !isStaff(NO_ACCESS));

const reader: Access = { globalAdmin: false, global: ['schedule.read'], byEvent: {} };
assert.ok(can(reader, 'schedule.read', 7) && !can(reader, 'schedule.edit', 7));
assert.ok(canSeeEvent(reader, 7));

const admin: Access = { globalAdmin: true, global: [], byEvent: {} };
assert.ok(can(admin, 'roles.manage') && can(admin, 'slack.send_live', 99));

const mixed: Access = {
	globalAdmin: false,
	global: ['schedule.read'],
	byEvent: { 1: ['ai.use'], 3: ['people.edit'] }
};
const narrow = narrowAccess(mixed, [1, 2]);
assert.ok(
	can(narrow, 'schedule.read', 1) && can(narrow, 'schedule.read', 2) && can(narrow, 'ai.use', 1),
	'global wird auf die Veranstaltungen verteilt'
);
assert.ok(
	!can(narrow, 'schedule.read', 3) &&
		!can(narrow, 'people.edit', 3) &&
		!can(narrow, 'schedule.read'),
	'außerhalb nichts, global nichts'
);
const narrowAdmin = narrowAccess(admin, [5]);
assert.ok(
	can(narrowAdmin, 'roles.manage', 5) &&
		!can(narrowAdmin, 'roles.manage', 6) &&
		!narrowAdmin.globalAdmin
);
assert.ok(
	!can(planner, 'ai.use', 1) && !can(planner, 'ai.log', 1),
	'KI-Rechte folgen aus keinem anderen'
);

console.log('permissions ok');
