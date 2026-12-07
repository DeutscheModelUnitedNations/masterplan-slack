// Shuttles: Startorte pro Tag, Status, Lagebild.
import { db } from '$api/db/db';
import { schemaBuilder } from '$api/rumble';
import { requireOn, requireSameEvent } from '$api/services/guard';
import { copyDayStarts, requirePeopleOfEvent, setDayStarts } from '$api/services/shuttles';
import { DayStartRef } from './objects';

schemaBuilder.queryFields((t) => ({
	dayStarts: t.drizzleField({
		type: [DayStartRef],
		args: { dayId: t.arg.int({ required: true }) },
		resolve: async (query, _root, { dayId }, ctx) =>
			db.query.personDayStarts.findMany(query({ ...(await ctx.abilities.personDayStarts.filter('read')).merge({ where: { dayId } }).query.many, orderBy: { id: 'asc' } }))
	})
}));

schemaBuilder.mutationFields((t) => ({
	// Für eine Person oder eine ganze Gruppe; locationId leer entfernt den Startort.
	setDayStarts: t.field({
		type: 'Boolean',
		args: { dayId: t.arg.int({ required: true }), personIds: t.arg.intList({ required: true }), locationId: t.arg.int() },
		resolve: async (_root, { dayId, personIds, locationId }, ctx) => {
			const eventId = await requireOn(ctx.access, 'shuttles.edit', 'day', dayId);
			await requirePeopleOfEvent(personIds, eventId);
			if (locationId != null) await requireSameEvent('location', locationId, eventId);
			await setDayStarts(dayId, [...new Set(personIds)], locationId ?? null);
			return true;
		}
	}),
	copyDayStarts: t.field({
		type: 'Boolean',
		args: { fromDayId: t.arg.int({ required: true }), toDayId: t.arg.int({ required: true }) },
		resolve: async (_root, { fromDayId, toDayId }, ctx) => {
			const eventId = await requireOn(ctx.access, 'shuttles.edit', 'day', toDayId);
			await requireSameEvent('day', fromDayId, eventId);
			await copyDayStarts(fromDayId, toDayId);
			return true;
		}
	})
}));
