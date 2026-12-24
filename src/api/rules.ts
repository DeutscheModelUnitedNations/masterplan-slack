// Alle Leseregeln (und Update/Delete-Filter) an einer Stelle. Grundlage ist `reach(perm)` aus dem
// Kontext: 'all' erlaubt alles, sonst nur Zeilen der Veranstaltungen/Jahrgänge, wo die Berechtigung gilt.
import { canSeeEvent, canSomewhere, type Permission } from '#lib/permissions.ts';
import type { Reach } from './context';
import { abilityBuilder, type ApiContext } from './rumble';

type Ctx = Pick<ApiContext, 'reach'>;

// Mehrere Berechtigungen, von denen eine reicht (z. B. der Ablaufplan braucht die Personenliste).
function anyOf(ctx: Ctx, perms: Permission[]): Reach {
	const reaches = perms.map((p) => ctx.reach(p));
	if (reaches.includes('all')) return 'all';
	const list = reaches as Exclude<Reach, 'all'>[];
	return {
		events: [...new Set(list.flatMap((r) => r.events))],
		editions: [...new Set(list.flatMap((r) => r.editions))],
		projects: [...new Set(list.flatMap((r) => r.projects))]
	};
}

const inEvents = (r: Reach) =>
	r === 'all' ? ('allow' as const) : { where: { eventId: { in: r.events } } };
const inEditions = (r: Reach) =>
	r === 'all' ? ('allow' as const) : { where: { editionId: { in: r.editions } } };

// Orte/Gruppen sind über `scope` auch im Jahrgang bzw. (nur Orte) im ganzen Projekt sichtbar.
const visible = (r: Reach) =>
	r === 'all'
		? ('allow' as const)
		: {
				where: {
					OR: [
						{ eventId: { in: r.events } },
						{ scope: 'year' as const, event: { editionId: { in: r.editions } } },
						{ scope: 'project' as const, event: { edition: { project: { in: r.projects } } } }
					]
				}
			};

// Jahrgänge tragen nur Projekt und Jahr - lesen darf sie jede:r Eingeloggte.
abilityBuilder.editions.allow('read');

abilityBuilder.events.allow('read').when(({ access }) =>
	access.globalAdmin || access.global.length > 0
		? 'allow'
		: {
				where: {
					id: {
						in: Object.keys(access.byEvent)
							.map(Number)
							.filter((id) => canSeeEvent(access, id))
					}
				}
			}
);
abilityBuilder.events.allow(['update', 'delete']).when((ctx) => {
	const r = ctx.reach('events.manage');
	return r === 'all' ? 'allow' : { where: { id: { in: r.events } } };
});

// Der Slack-Versand und das Lagebild wählen auch einen Tag.
abilityBuilder.scheduleDays
	.allow('read')
	.when((ctx) => inEvents(anyOf(ctx, ['schedule.read', 'slack.send_test', 'shuttles.read'])));
abilityBuilder.scheduleDays
	.allow(['update', 'delete'])
	.when((ctx) => inEvents(ctx.reach('schedule.edit')));
abilityBuilder.scheduleItems.allow('read').when((ctx) => inEvents(ctx.reach('schedule.read')));
abilityBuilder.scheduleItems
	.allow(['update', 'delete'])
	.when((ctx) => inEvents(ctx.reach('schedule.edit')));
abilityBuilder.scheduleAssignments.allow('read').when((ctx) => {
	const r = ctx.reach('schedule.read');
	return r === 'all' ? 'allow' : { where: { item: { eventId: { in: r.events } } } };
});

abilityBuilder.personDayStarts.allow('read').when((ctx) => {
	const r = ctx.reach('shuttles.read');
	return r === 'all' ? 'allow' : { where: { day: { eventId: { in: r.events } } } };
});

// Fahrzeuge: im Ablaufplan auswählbar, im Lagebild gepflegt.
abilityBuilder.vehicles
	.allow('read')
	.when((ctx) => inEvents(anyOf(ctx, ['schedule.read', 'shuttles.read'])));
abilityBuilder.vehicles
	.allow(['update', 'delete'])
	.when((ctx) => inEvents(ctx.reach('shuttles.edit')));

abilityBuilder.mutedWarnings.allow('read').when((ctx) => inEvents(ctx.reach('shuttles.read')));

// Ablaufplan und Gruppen brauchen die Personenliste zum Einteilen.
abilityBuilder.people
	.allow('read')
	.when((ctx) =>
		inEditions(anyOf(ctx, ['people.read', 'schedule.read', 'groups.read', 'shuttles.read']))
	);
abilityBuilder.people
	.allow(['update', 'delete'])
	.when((ctx) => inEditions(ctx.reach('people.edit')));

// Der Ablaufplan zeigt und wählt Orte und teilt ganze Gruppen ein.
abilityBuilder.locations
	.allow('read')
	.when((ctx) => visible(anyOf(ctx, ['locations.read', 'schedule.read', 'shuttles.read'])));
abilityBuilder.locations
	.allow(['update', 'delete'])
	.when((ctx) => visible(ctx.reach('locations.edit')));
abilityBuilder.groups
	.allow('read')
	.when((ctx) => visible(anyOf(ctx, ['groups.read', 'schedule.read', 'shuttles.read'])));
abilityBuilder.groups.allow(['update', 'delete']).when((ctx) => visible(ctx.reach('groups.edit')));
abilityBuilder.groupMembers.allow('read').when((ctx) => {
	const v = visible(anyOf(ctx, ['groups.read', 'schedule.read', 'shuttles.read']));
	return v === 'allow' ? v : { where: { group: v.where } };
});

// Rollen gelten für alle; Zuweisungen sieht man nur aus Geltungsbereichen mit roles.manage.
abilityBuilder.roles
	.allow('read')
	.when(({ access }) => (canSomewhere(access, 'roles.manage') ? 'allow' : undefined));
abilityBuilder.roleAssignments.allow('read').when((ctx) => {
	const r = ctx.reach('roles.manage');
	return r === 'all' ? 'allow' : { where: { editionId: { in: r.editions } } };
});
