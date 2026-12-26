// Personen, Orte, Gruppen und die Adresssuche.
import { assertFindFirstExists } from '@m1212e/rumble';
import { db } from '#api/db/db.ts';
import { schemaBuilder, type ApiContext } from '#api/rumble.ts';
import { mcpTool } from '#api/mcp/mcpTool.ts';
import { searchAddress, type GeocodeResult } from '#api/services/geocode.ts';
import { drivingRoute, validPoint } from '#api/services/routing.ts';
import {
	requireOn,
	requirePermission,
	requireSameEvent,
	requireSomewhere
} from '#api/services/guard.ts';
import { viewerOf } from '#api/services/ownership.ts';
import {
	createPerson,
	deletePerson,
	isOwnPerson,
	mergePerson,
	setPresences,
	updatePerson
} from '#api/services/people.ts';
import { requirePeopleOfEvent } from '#api/services/shuttles.ts';
import {
	createGroup,
	createLocation,
	deleteGroup,
	deleteLocation,
	renameGroup,
	setGroupMember,
	setGroupScope,
	setLocationParent,
	setLocationScope,
	updateLocation
} from '#api/services/places.ts';
import { GroupRef, LocationRef, PersonRef } from './objects';

// Orte/Gruppen, die in der Veranstaltung sichtbar sind: eigene, im Jahrgang geteilte und
// (nur Orte) im ganzen Projekt geteilte. Das ist Sichtbarkeit, keine Berechtigung - die
// Leseregel kommt per merge dazu.
async function visibleIn(eventId: number) {
	const v = await viewerOf(eventId);
	return {
		OR: [
			{ eventId },
			{ scope: 'year' as const, event: { editionId: v.editionId } },
			{ scope: 'project' as const, event: { edition: { project: v.project } } }
		]
	};
}

const byName = { name: 'asc' as const, id: 'asc' as const };
const readPerson = async (ctx: ApiContext, id: number) =>
	(await ctx.abilities.people.filter('read')).merge({ where: { id } }).query.single;

const GeocodeRef = schemaBuilder.objectRef<GeocodeResult>('GeocodeResult').implement({
	fields: (t) => ({
		name: t.exposeString('name'),
		lat: t.exposeFloat('lat'),
		lng: t.exposeFloat('lng')
	})
});

schemaBuilder.queryFields((t) => ({
	// Personen gehören dem Jahrgang der Veranstaltung (VBT und Konferenz teilen sie).
	people: t.drizzleField({
		type: [PersonRef],
		args: { eventId: t.arg.int({ required: true }) },
		resolve: async (query, _root, { eventId }, ctx) => {
			const { editionId } = await viewerOf(eventId);
			return db.query.people.findMany(
				query({
					...(await ctx.abilities.people.filter('read')).merge({ where: { editionId } }).query.many,
					orderBy: byName
				})
			);
		}
	}),
	locations: t.drizzleField({
		type: [LocationRef],
		args: { eventId: t.arg.int({ required: true }) },
		resolve: async (query, _root, { eventId }, ctx) =>
			db.query.locations.findMany(
				query({
					...(await ctx.abilities.locations.filter('read')).merge({
						where: await visibleIn(eventId)
					}).query.many,
					orderBy: byName
				})
			)
	}),
	groups: t.drizzleField({
		type: [GroupRef],
		args: { eventId: t.arg.int({ required: true }) },
		resolve: async (query, _root, { eventId }, ctx) =>
			db.query.groups.findMany(
				query({
					...(await ctx.abilities.groups.filter('read')).merge({ where: await visibleIn(eventId) })
						.query.many,
					orderBy: byName
				})
			)
	}),
	geocode: t.field({
		type: [GeocodeRef],
		args: { q: t.arg.string({ required: true }) },
		resolve: async (_root, { q }, ctx) => {
			requireSomewhere(ctx.access, 'locations.edit');
			if (q.trim().length < 3) return [];
			return searchAddress(q.trim()).catch(() => []);
		}
	}),
	// Autoroute für Shuttles (Karte + Fahrtzeit im Dialog und in der Kalender-Detailansicht). JSON: Route | null.
	// Koordinaten kommen vom Client, der die Orte ohnehin kennt; hier wird nur weitergereicht.
	drivingRoute: t.field({
		type: 'JSON',
		nullable: true,
		args: {
			fromLat: t.arg.float({ required: true }),
			fromLng: t.arg.float({ required: true }),
			toLat: t.arg.float({ required: true }),
			toLng: t.arg.float({ required: true })
		},
		resolve: async (_root, { fromLat, fromLng, toLat, toLng }, ctx) => {
			requireSomewhere(ctx.access, 'schedule.read');
			const from = { lat: fromLat, lng: fromLng };
			const to = { lat: toLat, lng: toLng };
			if (!validPoint(from) || !validPoint(to)) return null;
			return drivingRoute(from, to).catch(() => null);
		}
	})
}));

schemaBuilder.mutationFields((t) => {
	const id = () => t.arg.int({ required: true });
	const done = async (work: Promise<unknown>) => (await work, true);
	return {
		// ---- Personen ----
		createPerson: t.drizzleField({
			type: PersonRef,
			args: {
				eventId: id(),
				name: t.arg.string({ required: true }),
				email: t.arg.string(),
				noDriving: t.arg.boolean()
			},
			resolve: async (query, _root, { eventId, name, email, noDriving }, ctx) => {
				requirePermission(ctx.access, 'people.edit', eventId);
				const person = await createPerson(eventId, name, email, Boolean(noDriving), ctx.by);
				return db.query.people
					.findFirst(query(await readPerson(ctx, person.id)))
					.then(assertFindFirstExists);
			}
		}),
		// Weggelassen = unverändert, email null = keine
		updatePerson: t.field({
			type: 'Boolean',
			args: {
				id: id(),
				name: t.arg.string(),
				email: t.arg.string(),
				noDriving: t.arg.boolean()
			},
			resolve: async (_root, args, ctx) => {
				await requireOn(ctx.access, 'people.edit', 'person', args.id);
				const { id, ...input } = args;
				return done(updatePerson(id, input, ctx.by));
			}
		}),
		// presences: Presence[] (#lib/presence), ersetzt die bisherigen in dieser Veranstaltung. Die eigenen
		// darf jede Person selbst setzen.
		setPresences: t.field({
			extensions: mcpTool({
				textArguments: ['presences'],
				description:
					'Sets when the people are present at this event: presences is a list of { from: "YYYY-MM-DD HH:MM", to: "YYYY-MM-DD HH:MM" } (empty list = always present), replacing what was there.'
			}),
			type: 'Boolean',
			args: {
				personIds: t.arg.intList({ required: true }),
				eventId: t.arg.int({ required: true }),
				presences: t.arg({ type: 'JSON', required: true })
			},
			resolve: async (_root, { personIds, eventId, presences }, ctx) => {
				const ids = [...new Set(personIds)];
				if (!ids.length) return true;
				if (ids.length > 1 || !(await isOwnPerson(ctx.email, ids[0])))
					requirePermission(ctx.access, 'people.edit', eventId);
				await requirePeopleOfEvent(ids, eventId);
				return done(setPresences(ids, eventId, presences, undefined, ctx.by));
			}
		}),
		deletePerson: t.field({
			type: 'Boolean',
			args: { id: id() },
			resolve: async (_root, args, ctx) => {
				await requireOn(ctx.access, 'people.edit', 'person', args.id);
				return done(deletePerson(args.id, ctx.by));
			}
		}),
		// Person `id` in `intoId` überführen (Zuordnungen, Gruppen) und löschen.
		mergePerson: t.field({
			type: 'Boolean',
			args: { id: id(), intoId: id() },
			resolve: async (_root, args, ctx) => {
				const eventId = await requireOn(ctx.access, 'people.edit', 'person', args.id);
				await requireSameEvent('person', args.intoId, eventId);
				return done(mergePerson(args.id, args.intoId, ctx.by));
			}
		}),

		// ---- Orte ----
		createLocation: t.drizzleField({
			extensions: mcpTool({ textArguments: ['name', 'address'] }),
			type: LocationRef,
			args: {
				eventId: id(),
				name: t.arg.string({ required: true }),
				lat: t.arg.float(),
				lng: t.arg.float(),
				address: t.arg.string()
			},
			resolve: async (query, _root, { eventId, ...input }, ctx) => {
				requirePermission(ctx.access, 'locations.edit', eventId);
				const location = await createLocation(eventId, input, ctx.by);
				return db.query.locations
					.findFirst(
						query(
							(await ctx.abilities.locations.filter('read')).merge({ where: { id: location.id } })
								.query.single
						)
					)
					.then(assertFindFirstExists);
			}
		}),
		updateLocation: t.field({
			extensions: mcpTool({
				textArguments: ['name', 'address'],
				textOf: 'locations',
				riders: (a) => ({ locations: a.id })
			}),
			type: 'Boolean',
			// Weggelassen = unverändert, null leert
			args: {
				id: id(),
				name: t.arg.string(),
				lat: t.arg.float(),
				lng: t.arg.float(),
				address: t.arg.string()
			},
			resolve: async (_root, { id, ...input }, ctx) => {
				await requireOn(ctx.access, 'locations.edit', 'location', id);
				return done(updateLocation(id, input, ctx.by));
			}
		}),
		setLocationScope: t.field({
			extensions: mcpTool({ textArguments: ['scope'] }),
			type: 'Boolean',
			args: { id: id(), scope: t.arg.string({ required: true }) },
			resolve: async (_root, args, ctx) => {
				await requireOn(ctx.access, 'locations.edit', 'location', args.id);
				return done(setLocationScope(args.id, args.scope, ctx.by));
			}
		}),
		// parentId null: oberster Ort. Der Eltern-Ort muss in einer Veranstaltung sichtbar sein, in der
		// man Orte bearbeiten darf; Reichweite und Zyklen prüft der Service.
		setLocationParent: t.field({
			extensions: mcpTool({ riders: (a) => ({ locations: a.id }) }),
			type: 'Boolean',
			args: { id: id(), parentId: t.arg.int() },
			resolve: async (_root, { id, parentId }, ctx) => {
				const eventId = await requireOn(ctx.access, 'locations.edit', 'location', id);
				if (parentId != null) await requireSameEvent('location', parentId, eventId);
				return done(setLocationParent(id, parentId ?? null, ctx.by));
			}
		}),
		deleteLocation: t.field({
			extensions: mcpTool({ riders: (a) => ({ locations: a.id }) }),
			type: 'Boolean',
			args: { id: id() },
			resolve: async (_root, args, ctx) => {
				await requireOn(ctx.access, 'locations.edit', 'location', args.id);
				return done(deleteLocation(args.id, ctx.by));
			}
		}),

		// ---- Gruppen ----
		createGroup: t.drizzleField({
			extensions: mcpTool({ textArguments: ['name'] }),
			type: GroupRef,
			args: { eventId: id(), name: t.arg.string({ required: true }) },
			resolve: async (query, _root, { eventId, name }, ctx) => {
				requirePermission(ctx.access, 'groups.edit', eventId);
				const group = await createGroup(eventId, name, ctx.by);
				return db.query.groups
					.findFirst(
						query(
							(await ctx.abilities.groups.filter('read')).merge({ where: { id: group.id } }).query
								.single
						)
					)
					.then(assertFindFirstExists);
			}
		}),
		renameGroup: t.field({
			extensions: mcpTool({ textArguments: ['name'], textOf: 'groups' }),
			type: 'Boolean',
			args: { id: id(), name: t.arg.string({ required: true }) },
			resolve: async (_root, args, ctx) => {
				await requireOn(ctx.access, 'groups.edit', 'group', args.id);
				return done(renameGroup(args.id, args.name, ctx.by));
			}
		}),
		setGroupScope: t.field({
			extensions: mcpTool({ textArguments: ['scope'] }),
			type: 'Boolean',
			args: { id: id(), scope: t.arg.string({ required: true }) },
			resolve: async (_root, args, ctx) => {
				await requireOn(ctx.access, 'groups.edit', 'group', args.id);
				return done(setGroupScope(args.id, args.scope, ctx.by));
			}
		}),
		deleteGroup: t.field({
			extensions: mcpTool({}),
			type: 'Boolean',
			args: { id: id() },
			resolve: async (_root, args, ctx) => {
				await requireOn(ctx.access, 'groups.edit', 'group', args.id);
				return done(deleteGroup(args.id, ctx.by));
			}
		}),
		setGroupMember: t.field({
			extensions: mcpTool({}),
			type: 'Boolean',
			args: { groupId: id(), personId: id(), member: t.arg.boolean({ required: true }) },
			resolve: async (_root, args, ctx) => {
				const eventId = await requireOn(ctx.access, 'groups.edit', 'group', args.groupId);
				await requireSameEvent('person', args.personId, eventId);
				return done(setGroupMember(args.groupId, args.personId, args.member, ctx.by));
			}
		})
	};
});
