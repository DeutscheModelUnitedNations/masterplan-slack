import { assertFindFirstExists } from '@m1212e/rumble';
import { db } from '#api/db/db.ts';
import { schemaBuilder, type ApiContext } from '#api/rumble.ts';
import { EventRef } from './objects';
import { requirePermission } from '#api/services/guard.ts';
import { createEvent, deleteEvent, parseEventFields, updateEvent } from '#api/services/events.ts';
import { cancellingTrips } from '#api/services/shuttleBot.ts';
import { copyEvent } from '#api/services/copy.ts';

const readable = async (ctx: ApiContext, id: number) =>
	(await ctx.abilities.events.filter('read')).merge({ where: { id } }).query.single;

schemaBuilder.queryFields((t) => ({
	events: t.drizzleField({
		type: [EventRef],
		resolve: async (query, _root, _args, ctx) =>
			db.query.events.findMany(query((await ctx.abilities.events.filter('read')).query.many))
	})
}));

schemaBuilder.mutationFields((t) => {
	const fields = {
		project: t.arg.string({ required: true }),
		year: t.arg.int({ required: true }),
		kind: t.arg.string({ required: true }),
		name: t.arg.string()
	};
	return {
		// Anlegen braucht events.manage für alle Veranstaltungen - die neue gibt es ja noch nicht.
		createEvent: t.drizzleField({
			type: EventRef,
			args: fields,
			resolve: async (query, _root, args, ctx) => {
				requirePermission(ctx.access, 'events.manage');
				const { id } = await createEvent(parseEventFields(args));
				return db.query.events
					.findFirst(query(await readable(ctx, id)))
					.then(assertFindFirstExists);
			}
		}),
		updateEvent: t.field({
			type: 'Boolean',
			args: { id: t.arg.int({ required: true }), ...fields },
			resolve: async (_root, { id, ...args }, ctx) => {
				requirePermission(ctx.access, 'events.manage', id);
				await updateEvent(id, parseEventFields(args));
				return true;
			}
		}),
		// Kopie mit um days Tage verschobenen Daten (services/copy.ts); braucht events.manage für alle.
		copyEvent: t.drizzleField({
			type: EventRef,
			args: {
				sourceId: t.arg.int({ required: true }),
				days: t.arg.int({ required: true }),
				withPeople: t.arg.boolean({ required: true }),
				...fields
			},
			resolve: async (query, _root, { sourceId, days, withPeople, ...args }, ctx) => {
				requirePermission(ctx.access, 'events.manage');
				const id = await copyEvent(sourceId, parseEventFields(args), days, withPeople);
				return db.query.events
					.findFirst(query(await readable(ctx, id)))
					.then(assertFindFirstExists);
			}
		}),
		deleteEvent: t.field({
			type: 'Boolean',
			args: { id: t.arg.int({ required: true }) },
			resolve: async (_root, { id }, ctx) => {
				requirePermission(ctx.access, 'events.manage', id);
				await cancellingTrips(id, () => deleteEvent(id));
				return true;
			}
		})
	};
});
