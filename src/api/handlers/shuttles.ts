// Shuttles: Startorte pro Tag, Status, Lagebild.
import { error } from '@sveltejs/kit';
import { can, DENIED } from '#lib/permissions.ts';
import { PLANNING_KINDS } from '#lib/positions.ts';
import { eq } from 'drizzle-orm';
import { db, schema } from '#api/db/db.ts';
import { schemaBuilder, type ApiContext } from '#api/rumble.ts';
import { mcpTool } from '#api/mcp/mcpTool.ts';
import { requireOn, requirePermission, requireSameEvent } from '#api/services/guard.ts';
import { getDay, setAssignment, touchItem } from '#api/services/schedule.ts';
import {
	addPassengerLive,
	copyDayStarts,
	createVehicle,
	transferDraft,
	vehicleTrips,
	deleteVehicle,
	updateVehicle,
	lagebild,
	muteWarning,
	parseNow,
	setLateMinutes,
	requirePeopleOfEvent,
	setArrived,
	setDayStarts,
	setDelay,
	setDeparted,
	setMissed,
	shuttleAccess,
	shuttlePeople
} from '#api/services/shuttles.ts';
import { sendTest, setShuttleSlack, settingsOf, tripChanged } from '#api/services/shuttleBot.ts';
import { changes } from '#api/services/live.ts';
import { itemSnapshot, record } from '#api/services/trash.ts';
import { sendAlertTest, setAlertChannel } from '#api/services/shuttleAlerts.ts';
import { DayStartRef, VehicleRef } from './objects';

// Bearbeiten (alle Shuttles) oder in genau diesem Shuttle eingeteilt, ob am Steuer oder nicht.
async function requirePassengerOrEditor(ctx: ApiContext, itemId: number) {
	const a = await shuttleAccess(ctx.email, ctx.access, itemId);
	if (!a.editor && !a.passenger) error(403, DENIED);
	// Bei „live“ schreibt das sofort alle in der Fahrt an
	if (ctx.impersonated && (await settingsOf(a.item.eventId)).mode === 'live')
		error(403, 'Als andere Person angemeldet löst du keine echten Slack-Nachrichten aus.');
	return a;
}

schemaBuilder.queryFields((t) => ({
	dayStarts: t.drizzleField({
		type: [DayStartRef],
		args: { dayId: t.arg.int({ required: true }) },
		resolve: async (query, _root, { dayId }, ctx) =>
			db.query.personDayStarts.findMany(
				query({
					...(await ctx.abilities.personDayStarts.filter('read')).merge({ where: { dayId } }).query
						.many,
					orderBy: { id: 'asc' }
				})
			)
	}),
	vehicles: t.drizzleField({
		type: [VehicleRef],
		args: { eventId: t.arg.int({ required: true }) },
		resolve: async (query, _root, { eventId }, ctx) =>
			db.query.vehicles.findMany(
				query({
					...(await ctx.abilities.vehicles.filter('read')).merge({ where: { eventId } }).query.many,
					orderBy: { name: 'asc', id: 'asc' }
				})
			)
	}),
	// Fahrten mit Fahrzeug der Veranstaltung (JSON, VehicleTrip[]): für den Programmpunkt-Dialog
	vehicleTrips: t.field({
		type: 'JSON',
		args: { eventId: t.arg.int({ required: true }) },
		resolve: async (_root, { eventId }, ctx) => {
			if (!can(ctx.access, 'schedule.read', eventId))
				requirePermission(ctx.access, 'shuttles.read', eventId);
			return vehicleTrips(eventId, can(ctx.access, 'schedule.edit', eventId));
		}
	}),
	// Vorausgefüllte Leerfahrt vor einer Fahrt (JSON, TransferDraft); angelegt wird erst im Dialog
	transferDraft: t.field({
		type: 'JSON',
		args: { itemId: t.arg.int({ required: true }) },
		resolve: async (_root, { itemId }, ctx) => {
			await requireOn(ctx.access, 'schedule.edit', 'item', itemId);
			return transferDraft(itemId);
		}
	}),
	// Positionen, Warnungen (mit `muted`) und Shuttles eines Tages. today/minutes: Browser-Lokalzeit.
	// JSON: Lagebild (services/shuttles.ts). Mit nur „Ablaufplan ansehen“ kommt, was der Ablaufplan zeigt:
	// Planungswarnungen, Tagesbeginn laut Plan und Fahrten, nicht wer gerade wo ist.
	lagebild: t.field({
		type: 'JSON',
		args: {
			dayId: t.arg.int({ required: true }),
			today: t.arg.string({ required: true }),
			minutes: t.arg.int({ required: true })
		},
		resolve: async (_root, { dayId, today, minutes }, ctx) => {
			const { eventId } = await getDay(dayId);
			const everything = can(ctx.access, 'shuttles.read', eventId);
			if (!everything) requirePermission(ctx.access, 'schedule.read', eventId);
			const lage = await lagebild(dayId, parseNow(today, minutes));
			if (everything) return lage;
			return {
				starts: lage.starts,
				warnings: lage.warnings.filter((w) => PLANNING_KINDS.includes(w.kind)),
				shuttles: lage.shuttles
			};
		}
	}),
	// Für „Person hinzufügen“: alle Namen des Jahrgangs (nur Namen) und wer zur gleichen Zeit schon
	// in einem anderen Shuttle sitzt oder abwesend ist. JSON: { id, name, busy, absent }[].
	shuttlePeople: t.field({
		type: 'JSON',
		args: { itemId: t.arg.int({ required: true }) },
		resolve: async (_root, { itemId }, ctx) =>
			shuttlePeople((await requirePassengerOrEditor(ctx, itemId)).item)
	})
}));

schemaBuilder.subscriptionFields((t) => ({
	// Nur das Signal, dass sich irgendwo etwas geändert hat, ohne Inhalt (services/live.ts). Deshalb für
	// alle Angemeldeten, auch für „Mein Plan“ ohne Rolle; ohne Sitzung antwortet hooks.server.ts mit 401.
	dataChanged: t.field({ type: 'Boolean', subscribe: () => changes(), resolve: () => true })
}));

schemaBuilder.mutationFields((t) => {
	const id = () => t.arg.int({ required: true });
	return {
		// Für eine Person oder eine ganze Gruppe; locationId leer entfernt den Startort.
		setDayStarts: t.field({
			extensions: mcpTool({}),
			type: 'Boolean',
			args: { dayId: id(), personIds: t.arg.intList({ required: true }), locationId: t.arg.int() },
			resolve: async (_root, { dayId, personIds, locationId }, ctx) => {
				const eventId = await requireOn(ctx.access, 'shuttles.edit', 'day', dayId);
				await requirePeopleOfEvent(personIds, eventId);
				if (locationId != null) await requireSameEvent('location', locationId, eventId);
				await setDayStarts(dayId, [...new Set(personIds)], locationId ?? null);
				return true;
			}
		}),
		createVehicle: t.field({
			extensions: mcpTool({
				textArguments: ['name', 'availableFrom', 'availableUntil', 'icon']
			}),
			type: 'Int',
			args: {
				eventId: id(),
				name: t.arg.string({ required: true }),
				seats: id(),
				plate: t.arg.string(),
				availableFrom: t.arg.string(),
				availableUntil: t.arg.string(),
				icon: t.arg.string()
			},
			resolve: async (_root, { eventId, ...input }, ctx) => {
				// Auch wer Fahrten plant, legt im Programmpunkt ein neues Fahrzeug an
				if (!can(ctx.access, 'schedule.edit', eventId))
					requirePermission(ctx.access, 'shuttles.edit', eventId);
				return createVehicle(eventId, input);
			}
		}),
		updateVehicle: t.field({
			extensions: mcpTool({
				textArguments: ['name', 'availableFrom', 'availableUntil', 'icon'],
				textOf: 'vehicles',
				riders: (a) => ({ vehicles: a.id })
			}),
			type: 'Boolean',
			// availableFrom/-Until: „2026-03-09T10:00“, leer = unbegrenzt, weggelassen = unverändert
			args: {
				id: id(),
				name: t.arg.string({ required: true }),
				seats: id(),
				plate: t.arg.string(),
				availableFrom: t.arg.string(),
				availableUntil: t.arg.string(),
				icon: t.arg.string()
			},
			resolve: async (_root, { id, ...input }, ctx) => {
				await requireOn(ctx.access, 'shuttles.edit', 'vehicle', id);
				await updateVehicle(id, input);
				return true;
			}
		}),
		// Fahrten mit diesem Fahrzeug bleiben, nur ohne Fahrzeug.
		deleteVehicle: t.field({
			extensions: mcpTool({ riders: (a) => ({ vehicles: a.id }) }),
			type: 'Boolean',
			args: { id: id() },
			resolve: async (_root, { id }, ctx) => {
				await requireOn(ctx.access, 'shuttles.edit', 'vehicle', id);
				await deleteVehicle(id);
				return true;
			}
		}),
		copyDayStarts: t.field({
			extensions: mcpTool({}),
			type: 'Boolean',
			args: { fromDayId: id(), toDayId: id() },
			resolve: async (_root, { fromDayId, toDayId }, ctx) => {
				const eventId = await requireOn(ctx.access, 'shuttles.edit', 'day', toDayId);
				await requireSameEvent('day', fromDayId, eventId);
				await copyDayStarts(fromDayId, toDayId);
				return true;
			}
		}),
		setShuttleDeparted: t.field({
			extensions: mcpTool({ riders: (a) => ({ items: a.itemId }) }),
			type: 'Boolean',
			args: { itemId: id(), departed: t.arg.boolean({ required: true }) },
			resolve: async (_root, { itemId, departed }, ctx) => {
				await requirePassengerOrEditor(ctx, itemId);
				await setDeparted(itemId, departed, ctx.by);
				tripChanged(itemId);
				return true;
			}
		}),
		setShuttleArrived: t.field({
			extensions: mcpTool({ riders: (a) => ({ items: a.itemId }) }),
			type: 'Boolean',
			args: { itemId: id(), arrived: t.arg.boolean({ required: true }) },
			resolve: async (_root, { itemId, arrived }, ctx) => {
				await requirePassengerOrEditor(ctx, itemId);
				await setArrived(itemId, arrived, ctx.by);
				tripChanged(itemId);
				return true;
			}
		}),
		// Verspätung melden darf, wer mitfährt. 0 = doch pünktlich.
		setShuttleDelay: t.field({
			extensions: mcpTool({ riders: (a) => ({ items: a.itemId }) }),
			type: 'Boolean',
			args: { itemId: id(), minutes: id() },
			resolve: async (_root, { itemId, minutes }, ctx) => {
				await requirePassengerOrEditor(ctx, itemId);
				await setDelay(itemId, minutes);
				tripChanged(itemId);
				return true;
			}
		}),
		setShuttleMissed: t.field({
			extensions: mcpTool({ riders: (a) => ({ items: a.itemId }) }),
			type: 'Boolean',
			args: { itemId: id(), personId: id(), missed: t.arg.boolean({ required: true }) },
			resolve: async (_root, { itemId, personId, missed }, ctx) => {
				await requirePassengerOrEditor(ctx, itemId);
				await setMissed(itemId, personId, missed);
				tripChanged(itemId);
				return true;
			}
		}),
		muteWarning: t.field({
			extensions: mcpTool({ textArguments: ['key'] }),
			type: 'Boolean',
			args: {
				eventId: id(),
				key: t.arg.string({ required: true }),
				muted: t.arg.boolean({ required: true })
			},
			resolve: async (_root, { eventId, key, muted }, ctx) => {
				requirePermission(ctx.access, 'shuttles.edit', eventId);
				await muteWarning(eventId, key, muted, ctx.by);
				return true;
			}
		}),
		setShuttleLateMinutes: t.field({
			extensions: mcpTool({ riders: (a) => ({ event: a.eventId }) }),
			type: 'Boolean',
			args: { eventId: id(), minutes: id() },
			resolve: async (_root, { eventId, minutes }, ctx) => {
				requirePermission(ctx.access, 'shuttles.edit', eventId);
				await setLateMinutes(eventId, minutes);
				return true;
			}
		}),
		// Automatische Slack-Nachrichten: einschalten braucht beide Rechte, weil danach ohne weiteren
		// Klick gesendet wird. Ausschalten darf, wer Shuttles bearbeitet.
		setShuttleSlack: t.field({
			extensions: mcpTool({
				textArguments: ['mode'],
				outward: (a) => a.mode === 'live',
				description:
					'Automatic Slack messages about shuttles: mode off, test (test channel) or live (direct messages to the people in each shuttle, leadMinutes before departure).'
			}),
			type: 'Boolean',
			args: { eventId: id(), mode: t.arg.string({ required: true }), leadMinutes: id() },
			resolve: async (_root, { eventId, mode, leadMinutes }, ctx) => {
				requirePermission(ctx.access, 'shuttles.edit', eventId);
				if (mode !== 'off') requirePermission(ctx.access, 'slack.send_live', eventId);
				await setShuttleSlack(eventId, mode, leadMinutes);
				return true;
			}
		}),
		// Orga-Channel: dieselben Rechte wie das Einschalten; leer = keine Meldungen.
		setShuttleAlertChannel: t.field({
			extensions: mcpTool({ textArguments: ['channel'] }),
			type: 'Boolean',
			args: { eventId: id(), channel: t.arg.string({ required: true }) },
			resolve: async (_root, { eventId, channel }, ctx) => {
				requirePermission(ctx.access, 'shuttles.edit', eventId);
				requirePermission(ctx.access, 'slack.send_live', eventId);
				await setAlertChannel(eventId, channel);
				return true;
			}
		}),
		// Alle offenen Meldungen eines Tages in den Test-Channel (nur im Testmodus); liefert die Anzahl.
		sendShuttleAlertTest: t.field({
			extensions: mcpTool({}),
			type: 'Int',
			args: { dayId: id() },
			resolve: async (_root, { dayId }, ctx) => {
				const eventId = await requireOn(ctx.access, 'shuttles.edit', 'day', dayId);
				requirePermission(ctx.access, 'slack.send_test', eventId);
				return sendAlertTest(dayId);
			}
		}),
		// Nachricht zu einer Fahrt von Hand in den Test-Channel schicken (nur im Testmodus).
		sendShuttleTest: t.field({
			extensions: mcpTool({ textArguments: ['kind'] }),
			type: 'Boolean',
			args: { itemId: id(), kind: t.arg.string({ required: true }) },
			resolve: async (_root, { itemId, kind }, ctx) => {
				const { item } = await shuttleAccess(ctx.email, ctx.access, itemId);
				requirePermission(ctx.access, 'shuttles.edit', item.eventId);
				requirePermission(ctx.access, 'slack.send_test', item.eventId);
				await sendTest(itemId, kind);
				return true;
			}
		}),
		// Hinzufügen dürfen auch alle Eingeteilten, entfernen nur shuttles.edit.
		setShuttlePassenger: t.field({
			extensions: mcpTool({ riders: (a) => ({ items: a.itemId }) }),
			type: 'Boolean',
			args: { itemId: id(), personId: id(), assigned: t.arg.boolean({ required: true }) },
			resolve: async (_root, { itemId, personId, assigned }, ctx) => {
				const a = await requirePassengerOrEditor(ctx, itemId);
				if (!assigned && !a.editor) error(403, DENIED);
				await requirePeopleOfEvent([personId], a.item.eventId);
				const before = await itemSnapshot(itemId, db);
				if (assigned) await addPassengerLive(itemId, personId);
				else await setAssignment(itemId, personId, false);
				await touchItem(itemId, ctx.by);
				const [p] = await db
					.select({ name: schema.people.name })
					.from(schema.people)
					.where(eq(schema.people.id, personId));
				await record(db, {
					kind: 'item',
					entityId: itemId,
					text: `Personen: ${assigned ? '+' : '−'} ${p?.name ?? '?'} (unterwegs)`,
					by: ctx.by,
					eventId: a.item.eventId,
					before
				});
				tripChanged(itemId);
				return true;
			}
		})
	};
});
