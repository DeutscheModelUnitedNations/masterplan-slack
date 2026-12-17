import { assertFindFirstExists } from '@m1212e/rumble';
import { db } from '$api/db/db';
import { schemaBuilder } from '$api/rumble';
import { requireOn, requirePermission, requireSameEvent } from '$api/services/guard';
import { createDay, createItemOnDays, deleteDay, deleteItem, getDay, setAssignment, setDayPlanning, updateDay, updateItem } from '$api/services/schedule';
import { DayRef, ItemRef } from './objects';

schemaBuilder.queryFields((t) => ({
	// Datierte Tage chronologisch (asc stellt null ans Ende), undatierte in Anlage-Reihenfolge.
	// orderBy neben dem Filter: rumbles query.many trägt keine Sortierung weiter.
	days: t.drizzleField({
		type: [DayRef],
		args: { eventId: t.arg.int({ required: true }) },
		resolve: async (query, _root, { eventId }, ctx) =>
			db.query.scheduleDays.findMany(
				query({ ...(await ctx.abilities.scheduleDays.filter('read')).merge({ where: { eventId } }).query.many, orderBy: { date: 'asc', sortOrder: 'asc', id: 'asc' } })
			)
	}),
	items: t.drizzleField({
		type: [ItemRef],
		args: { dayId: t.arg.int({ required: true }) },
		resolve: async (query, _root, { dayId }, ctx) =>
			db.query.scheduleItems.findMany(
				query({ ...(await ctx.abilities.scheduleItems.filter('read')).merge({ where: { dayId } }).query.many, orderBy: { sortOrder: 'asc', id: 'asc' } })
			)
	})
}));

schemaBuilder.mutationFields((t) => {
	const itemFields = {
		time: t.arg.string(),
		endTime: t.arg.string(),
		timeNote: t.arg.string(),
		title: t.arg.string({ required: true }),
		locationId: t.arg.int(),
		// gesetzt = Shuttle von hier nach locationId
		fromLocationId: t.arg.int(),
		// nur bei Shuttles: line | driver | roles | all (Standard), siehe SHUTTLE_DETAILS
		shuttleDetail: t.arg.string(),
		teamInfo: t.arg.boolean()
	};
	const sameEventLocations = async (input: { locationId?: number | null; fromLocationId?: number | null }, eventId: number) => {
		if (input.locationId) await requireSameEvent('location', input.locationId, eventId);
		if (input.fromLocationId) await requireSameEvent('location', input.fromLocationId, eventId);
	};
	return {
		createDay: t.drizzleField({
			type: DayRef,
			args: { eventId: t.arg.int({ required: true }), label: t.arg.string({ required: true }), date: t.arg.string() },
			resolve: async (query, _root, { eventId, label, date }, ctx) => {
				requirePermission(ctx.access, 'schedule.edit', eventId);
				const { id } = await createDay(eventId, label, date);
				return db.query.scheduleDays.findFirst(query((await ctx.abilities.scheduleDays.filter('read')).merge({ where: { id } }).query.single)).then(assertFindFirstExists);
			}
		}),
		updateDay: t.field({
			type: 'Boolean',
			args: { id: t.arg.int({ required: true }), label: t.arg.string({ required: true }), date: t.arg.string() },
			resolve: async (_root, { id, label, date }, ctx) => {
				await requireOn(ctx.access, 'schedule.edit', 'day', id);
				await updateDay(id, label, date);
				return true;
			}
		}),
		// Planungsmodus: blendet den Tag in „Mein Plan“ aus
		setDayPlanning: t.field({
			type: 'Boolean',
			args: { id: t.arg.int({ required: true }), planning: t.arg.boolean({ required: true }) },
			resolve: async (_root, { id, planning }, ctx) => {
				await requireOn(ctx.access, 'schedule.edit', 'day', id);
				await setDayPlanning(id, planning);
				return true;
			}
		}),
		deleteDay: t.field({
			type: 'Boolean',
			args: { id: t.arg.int({ required: true }) },
			resolve: async (_root, { id }, ctx) => {
				await requireOn(ctx.access, 'schedule.edit', 'day', id);
				await deleteDay(id);
				return true;
			}
		}),
		// Mehrere Tage: derselbe Punkt wiederkehrend auf jedem davon. Liefert die neuen ids in Tag-Reihenfolge.
		createItem: t.field({
			type: ['Int'],
			args: { dayIds: t.arg.intList({ required: true }), ...itemFields },
			resolve: async (_root, { dayIds, ...input }, ctx) => {
				const days = [...new Set(dayIds)];
				if (days.length === 0) return [];
				const eventId = await requireOn(ctx.access, 'schedule.edit', 'day', days[0]);
				for (const d of days.slice(1)) await requireSameEvent('day', d, eventId);
				await sameEventLocations(input, eventId);
				return createItemOnDays(await Promise.all(days.map(getDay)), input);
			}
		}),
		// dayId: Punkt auf einen anderen Tag derselben Veranstaltung verschieben.
		updateItem: t.field({
			type: 'Boolean',
			args: { id: t.arg.int({ required: true }), dayId: t.arg.int({ required: true }), ...itemFields },
			resolve: async (_root, { id, dayId, ...input }, ctx) => {
				const eventId = await requireOn(ctx.access, 'schedule.edit', 'item', id);
				await requireSameEvent('day', dayId, eventId);
				await sameEventLocations(input, eventId);
				await updateItem(id, dayId, input);
				return true;
			}
		}),
		deleteItem: t.field({
			type: 'Boolean',
			args: { id: t.arg.int({ required: true }) },
			resolve: async (_root, { id }, ctx) => {
				await requireOn(ctx.access, 'schedule.edit', 'item', id);
				await deleteItem(id);
				return true;
			}
		}),
		setAssignment: t.field({
			type: 'Boolean',
			// driver: nur bei Shuttles sinnvoll; weggelassen bleibt die Markierung, wie sie ist.
			args: { itemId: t.arg.int({ required: true }), personId: t.arg.int({ required: true }), assigned: t.arg.boolean({ required: true }), driver: t.arg.boolean() },
			resolve: async (_root, { itemId, personId, assigned, driver }, ctx) => {
				const eventId = await requireOn(ctx.access, 'schedule.edit', 'item', itemId);
				await requireSameEvent('person', personId, eventId);
				await setAssignment(itemId, personId, assigned, driver);
				return true;
			}
		})
	};
});
