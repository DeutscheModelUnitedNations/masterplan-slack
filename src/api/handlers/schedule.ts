import { error } from '@sveltejs/kit';
import { assertFindFirstExists } from '@m1212e/rumble';
import { db } from '#api/db/db.ts';
import { schemaBuilder } from '#api/rumble.ts';
import { mcpTool } from '#api/mcp/mcpTool.ts';
import { requireOn, requirePermission, requireSameEvent } from '#api/services/guard.ts';
import { splitTrip, syncSplit } from '#api/services/split.ts';
import type { SplitField } from '#lib/shuttles.ts';
import {
	assignmentCounts,
	listChores,
	createDay,
	createItemOnDays,
	deleteDay,
	deleteItem,
	getDay,
	setAssignment,
	setDayPlanning,
	touchItem,
	updateDay,
	updateItem
} from '#api/services/schedule.ts';
import { cancellingTrips } from '#api/services/shuttleBot.ts';
import { itemSnapshot, recordItem } from '#api/services/trash.ts';
import { requirePeopleOfEvent, withoutDeleted } from '#api/services/shuttles.ts';
import type { ItemState } from '#lib/itemState.ts';
import { DayRef, ItemRef } from './objects';

const ItemPerson = schemaBuilder.inputType('ItemPerson', {
	fields: (t) => ({ id: t.int({ required: true }), driver: t.boolean(), responsible: t.boolean() })
});
// Ein Fahrzeug beim Aufteilen (#lib/shuttles SplitPart)
const SplitPartInput = schemaBuilder.inputType('SplitPartInput', {
	fields: (t) => ({
		vehicleId: t.int({ required: true }),
		personIds: t.intList({ required: true }),
		driverIds: t.intList({ required: true })
	})
});

// Nur grob: verglichen wird Feld für Feld, Unbekanntes gilt als anderer Stand.
function parseBase(value: unknown): ItemState | null {
	if (value == null) return null;
	const people = (value as ItemState).people;
	if (!Array.isArray(people) || people.some((p) => !Number.isInteger(p?.id)))
		error(400, 'Ungültiger Ausgangsstand.');
	return value as ItemState;
}

schemaBuilder.queryFields((t) => ({
	// Datierte Tage chronologisch (asc stellt null ans Ende), undatierte in Anlage-Reihenfolge.
	// orderBy neben dem Filter: rumbles query.many trägt keine Sortierung weiter.
	days: t.drizzleField({
		type: [DayRef],
		args: { eventId: t.arg.int({ required: true }) },
		resolve: async (query, _root, { eventId }, ctx) =>
			db.query.scheduleDays.findMany(
				query({
					...(await ctx.abilities.scheduleDays.filter('read')).merge({ where: { eventId } }).query
						.many,
					orderBy: { date: 'asc', sortOrder: 'asc', id: 'asc' }
				})
			)
	}),
	items: t.drizzleField({
		type: [ItemRef],
		args: { dayId: t.arg.int({ required: true }) },
		resolve: async (query, _root, { dayId }, ctx) =>
			db.query.scheduleItems.findMany(
				query({
					...(await ctx.abilities.scheduleItems.filter('read')).merge({ where: { dayId } }).query
						.many,
					orderBy: { time: 'asc', sortOrder: 'asc', id: 'asc' }
				})
			)
	}),
	// Zahl der Einteilungen je Person in der Veranstaltung (JSON, { personId: Zahl }), für die Personenliste
	assignmentCounts: t.field({
		type: 'JSON',
		args: { eventId: t.arg.int({ required: true }) },
		resolve: (_root, { eventId }, ctx) => {
			requirePermission(ctx.access, 'schedule.read', eventId);
			return assignmentCounts(eventId);
		}
	}),
	// Aufgaben mit den Eingeteilten (JSON, #lib/chores Chore[]): wer war wie oft dran
	chores: t.field({
		type: 'JSON',
		args: { eventId: t.arg.int({ required: true }) },
		resolve: (_root, { eventId }, ctx) => {
			requirePermission(ctx.access, 'schedule.read', eventId);
			return listChores(eventId);
		}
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
		// nur bei Shuttles: Fahrzeug derselben Veranstaltung
		vehicleId: t.arg.int(),
		teamInfo: t.arg.boolean(),
		// Hinweis (nur zur Info) statt Termin
		info: t.arg.boolean(),
		// Aufgabe (Spülen, Kochen …): zählt je Person mit; nicht zusammen mit info oder Shuttle
		chore: t.arg.boolean(),
		// Mindestbesetzung (1–999), nur bei Terminen und Aufgaben
		needed: t.arg.int(),
		// Genau diese Einteilung; weggelassen bleibt sie (bzw. neu: niemand)
		people: t.arg({ type: [ItemPerson] })
	};
	// Kein Programmpunkt ohne Person (people weggelassen beim Ändern = Einteilung bleibt)
	const NOBODY = 'Bitte mindestens eine Person einteilen.';
	const sameEventLocations = async (
		input: {
			locationId?: number | null;
			fromLocationId?: number | null;
			vehicleId?: number | null;
		},
		eventId: number
	) => {
		if (input.vehicleId) await requireSameEvent('vehicle', input.vehicleId, eventId);
		if (input.locationId) await requireSameEvent('location', input.locationId, eventId);
		if (input.fromLocationId) await requireSameEvent('location', input.fromLocationId, eventId);
	};
	return {
		createDay: t.drizzleField({
			// Neue Tage beginnen im Planungsmodus. Einen sichtbaren gibt ein KI-Assistent nur mit Freigabe frei.
			extensions: mcpTool({
				textArguments: ['label', 'date'],
				outward: (a) => a.planning === false,
				description:
					'Creates a day. It starts in planning mode (hidden from the team) unless planning is false.'
			}),
			type: DayRef,
			args: {
				eventId: t.arg.int({ required: true }),
				label: t.arg.string({ required: true }),
				date: t.arg.string(),
				planning: t.arg.boolean()
			},
			resolve: async (query, _root, { eventId, label, date, planning }, ctx) => {
				requirePermission(ctx.access, 'schedule.edit', eventId);
				const { id } = await createDay(eventId, label, date, db, planning ?? true);
				return db.query.scheduleDays
					.findFirst(
						query(
							(await ctx.abilities.scheduleDays.filter('read')).merge({ where: { id } }).query
								.single
						)
					)
					.then(assertFindFirstExists);
			}
		}),
		updateDay: t.field({
			extensions: mcpTool({
				textArguments: ['label', 'date'],
				textOf: 'scheduleDays',
				riders: (a) => ({ days: a.id })
			}),
			type: 'Boolean',
			args: {
				id: t.arg.int({ required: true }),
				label: t.arg.string({ required: true }),
				date: t.arg.string()
			},
			resolve: async (_root, { id, label, date }, ctx) => {
				await requireOn(ctx.access, 'schedule.edit', 'day', id);
				await updateDay(id, label, date);
				return true;
			}
		}),
		// Planungsmodus: blendet den Tag in „Mein Plan“ aus
		setDayPlanning: t.field({
			extensions: mcpTool({
				outward: (a) => a.planning === false,
				description:
					'Planning mode on hides a day from the team ("Mein Plan") and from sending; switching it off makes the day visible to all assigned team members.'
			}),
			type: 'Boolean',
			args: { id: t.arg.int({ required: true }), planning: t.arg.boolean({ required: true }) },
			resolve: async (_root, { id, planning }, ctx) => {
				await requireOn(ctx.access, 'schedule.edit', 'day', id);
				await setDayPlanning(id, planning);
				return true;
			}
		}),
		deleteDay: t.field({
			extensions: mcpTool({ riders: (a) => ({ days: a.id }) }),
			type: 'Boolean',
			args: { id: t.arg.int({ required: true }) },
			resolve: async (_root, { id }, ctx) => {
				const eventId = await requireOn(ctx.access, 'schedule.edit', 'day', id);
				await cancellingTrips(eventId, () => deleteDay(id));
				return true;
			}
		}),
		// Mehrere Tage: derselbe Punkt wiederkehrend auf jedem davon. Liefert die neuen ids in Tag-Reihenfolge.
		createItem: t.field({
			extensions: mcpTool({
				riders: (a) => ({ newTripOn: a.fromLocationId == null ? [] : a.dayIds }),
				textArguments: ['title', 'time', 'endTime', 'timeNote', 'shuttleDetail'],
				description:
					'Creates a schedule item on one or more days (the same item on each, returns the new ids). time/endTime as HH:MM; timeNote is free text like "danach"; a shuttle has fromLocationId and locationId (and usually a vehicleId); people with driver: true drive. At least one person is required.'
			}),
			type: ['Int'],
			args: { dayIds: t.arg.intList({ required: true }), ...itemFields },
			resolve: async (_root, { dayIds, people, ...input }, ctx) => {
				const days = [...new Set(dayIds)];
				if (days.length === 0) return [];
				if (!people?.length) error(400, NOBODY);
				const eventId = await requireOn(ctx.access, 'schedule.edit', 'day', days[0]);
				for (const d of days.slice(1)) await requireSameEvent('day', d, eventId);
				await sameEventLocations(input, eventId);
				await requirePeopleOfEvent(
					(people ?? []).map((p) => p.id),
					eventId
				);
				return createItemOnDays(await Promise.all(days.map(getDay)), input, people ?? [], ctx.by);
			}
		}),
		// dayId: Punkt auf einen anderen Tag derselben Veranstaltung verschieben.
		// Liefert null (gespeichert) oder, wenn base nicht mehr stimmt, einen ItemConflict (#lib/itemState).
		updateItem: t.field({
			extensions: mcpTool({
				riders: (a) => ({ items: a.id, newTripOn: a.fromLocationId == null ? [] : a.dayId }),
				textOf: 'scheduleItems',
				textArguments: ['title', 'time', 'endTime', 'timeNote', 'shuttleDetail'],
				description:
					'Replaces a schedule item: pass every field it should keep (read it first with graphql_query), omitted ones are cleared. dayId moves it to another day of the same event; people omitted keeps the assignment.'
			}),
			type: 'JSON',
			nullable: true,
			args: {
				id: t.arg.int({ required: true }),
				dayId: t.arg.int({ required: true }),
				base: t.arg({ type: 'JSON' }),
				...itemFields
			},
			resolve: async (_root, { id, dayId, base, people, ...input }, ctx) => {
				const eventId = await requireOn(ctx.access, 'schedule.edit', 'item', id);
				if (people && !people.length) error(400, NOBODY);
				await requireSameEvent('day', dayId, eventId);
				await sameEventLocations(input, eventId);
				const persons = people && (await withoutDeleted(people));
				await requirePeopleOfEvent(
					(persons ?? []).map((p) => p.id),
					eventId
				);
				return updateItem(id, dayId, input, {
					by: ctx.by,
					persons,
					base: parseBase(base)
				});
			}
		}),
		deleteItem: t.field({
			extensions: mcpTool({ riders: (a) => ({ items: a.id }) }),
			type: 'Boolean',
			// all: bei einer aufgeteilten Fahrt alle Teilfahrten (alle in derselben Veranstaltung)
			args: { id: t.arg.int({ required: true }), all: t.arg.boolean() },
			resolve: async (_root, { id, all }, ctx) => {
				const eventId = await requireOn(ctx.access, 'schedule.edit', 'item', id);
				await cancellingTrips(eventId, () => deleteItem(id, all ?? false, ctx.by));
				return true;
			}
		}),
		// Shuttle-Fahrt auf Fahrzeuge aufteilen. parts: [{ vehicleId, personIds, driverIds }] (services/split.ts)
		splitTrip: t.field({
			extensions: mcpTool({ riders: (a) => ({ items: a.itemId }) }),
			type: ['Int'],
			args: {
				itemId: t.arg.int({ required: true }),
				parts: t.arg({ type: [SplitPartInput], required: true })
			},
			resolve: async (_root, { itemId, parts }, ctx) => {
				await requireOn(ctx.access, 'schedule.edit', 'item', itemId);
				if (parts.some((p) => !p.personIds.length))
					error(400, 'Jedes Fahrzeug braucht mindestens eine Person.');
				return splitTrip(itemId, parts, ctx.by);
			}
		}),
		// Änderung einer Teilfahrt für die anderen übernehmen (fields: route, title, time, more)
		syncSplit: t.field({
			extensions: mcpTool({ textArguments: ['fields'], riders: (a) => ({ items: a.itemId }) }),
			type: 'Boolean',
			args: {
				itemId: t.arg.int({ required: true }),
				fields: t.arg.stringList({ required: true }),
				shift: t.arg.int({ required: true }),
				// „Bis“ für sich; weggelassen wie shift
				endShift: t.arg.int()
			},
			resolve: async (_root, { itemId, fields, shift, endShift }, ctx) => {
				await requireOn(ctx.access, 'schedule.edit', 'item', itemId);
				if (
					!fields.every((f) => ['route', 'title', 'time', 'more'].includes(f)) ||
					Math.abs(shift) > 1440 ||
					Math.abs(endShift ?? 0) > 1440
				)
					throw new Error('Ungültige Übernahme.');
				await syncSplit(itemId, fields as SplitField[], shift, endShift ?? shift, ctx.by);
				return true;
			}
		}),
		setAssignment: t.field({
			extensions: mcpTool({ riders: (a) => ({ items: a.itemId }) }),
			type: 'Boolean',
			// driver: nur bei Shuttles sinnvoll; weggelassen bleibt die Markierung, wie sie ist.
			args: {
				itemId: t.arg.int({ required: true }),
				personId: t.arg.int({ required: true }),
				assigned: t.arg.boolean({ required: true }),
				driver: t.arg.boolean()
			},
			resolve: async (_root, { itemId, personId, assigned, driver }, ctx) => {
				const eventId = await requireOn(ctx.access, 'schedule.edit', 'item', itemId);
				await requireSameEvent('person', personId, eventId);
				const before = await itemSnapshot(itemId, db);
				await setAssignment(itemId, personId, assigned, { driver });
				await touchItem(itemId, ctx.by);
				await recordItem(itemId, before, ctx.by, db);
				return true;
			}
		})
	};
});
