// Selbsttest für die Berechtigungslogik: node --experimental-strip-types scripts/check-permissions.ts
import assert from 'node:assert/strict';
import { can, canSeeConference, canSomewhere, isStaff, NO_ACCESS, type Access } from '../src/lib/permissions.ts';

const planner: Access = { globalAdmin: false, global: [], byConference: { 1: ['schedule.edit', 'slack.send_live'] } };
assert.ok(can(planner, 'schedule.edit', 1));
assert.ok(can(planner, 'schedule.read', 1), 'edit schließt read ein');
assert.ok(can(planner, 'slack.send_test', 1), 'send_live schließt send_test ein');
assert.ok(!can(planner, 'schedule.edit', 2), 'nur für die eigene Veranstaltung');
assert.ok(!can(planner, 'schedule.edit'), 'ohne conferenceId zählt nur global');
assert.ok(!can(planner, 'people.read', 1));
assert.ok(canSomewhere(planner, 'slack.send_test'));
assert.ok(canSeeConference(planner, 1) && !canSeeConference(planner, 2));
assert.ok(isStaff(planner) && !isStaff(NO_ACCESS));

const reader: Access = { globalAdmin: false, global: ['schedule.read'], byConference: {} };
assert.ok(can(reader, 'schedule.read', 7) && !can(reader, 'schedule.edit', 7));
assert.ok(canSeeConference(reader, 7));

const admin: Access = { globalAdmin: true, global: [], byConference: {} };
assert.ok(can(admin, 'roles.manage') && can(admin, 'slack.send_live', 99));

console.log('permissions ok');
