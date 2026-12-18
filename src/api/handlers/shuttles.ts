// Shuttles: Startorte pro Tag, Status, Lagebild.
import { error } from '@sveltejs/kit';
import { can } from '$lib/permissions';
import { db } from '$api/db/db';
import { schemaBuilder, type ApiContext } from '$api/rumble';
import { requireOn, requirePermission, requireSameEvent } from '$api/services/guard';
import { setAssignment, touchItem } from '$api/services/schedule';
import {
	addPassengerLive,
	copyDayStarts,
	createVehicle,
	createTransfer,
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
} from '$api/services/shuttles';
import { sendTest, setShuttleSlack, tripChanged } from '$api/services/shuttleBot';
import { changes } from '$api/services/live';
import { sendAlertTest, setAlertChannel } from '$api/services/shuttleAlerts';
import { DayStartRef, VehicleRef } from './objects';

const DENIED = 'Dafür fehlt dir die Berechtigung.';
// Bearbeiten (alle Shuttles) oder in genau diesem Shuttle eingeteilt, ob am Steuer oder nicht.
async function requirePassengerOrEditor(ctx: ApiContext, itemId: number) {
	const a = await shuttleAccess(ctx.email, ctx.access, itemId);
	if (!a.editor && !a.passenger) error(403, DENIED);
	return a;
}

schemaBuilder.queryFields((t) => ({
	dayStarts: t.drizzleField({
		type: [DayStartRef],
		args: { dayId: t.arg.int({ required: true }) },
		resolve: async (query, _root, { dayId }, ctx) =>
			db.query.personDayStarts.findMany(query({ ...(await ctx.abilities.personDayStarts.filter('read')).merge({ where: { dayId } }).query.many, orderBy: { id: 'asc' } }))
	}),
	vehicles: t.drizzleField({
		type: [VehicleRef],
		args: { eventId: t.arg.int({ required: true }) },
		resolve: async (query, _root, { eventId }, ctx) =>
			db.query.vehicles.findMany(query({ ...(await ctx.abilities.vehicles.filter('read')).merge({ where: { eventId } }).query.many, orderBy: { name: 'asc', id: 'asc' } }))
	}),
	// Fahrten mit Fahrzeug der Veranstaltung (JSON, VehicleTrip[]): für den Programmpunkt-Dialog
	vehicleTrips: t.field({
		type: 'JSON',
		args: { eventId: t.arg.int({ required: true }) },
		resolve: async (_root, { eventId }, ctx) => {
			if (!can(ctx.access, 'schedule.read', eventId)) requirePermission(ctx.access, 'shuttles.read', eventId);
			return vehicleTrips(eventId);
		}
	}),
	// Positionen, Warnungen (mit `muted`) und Shuttles eines Tages. today/minutes: Browser-Lokalzeit.
	// JSON: Lagebild (services/shuttles.ts).
	lagebild: t.field({
		type: 'JSON',
		args: { dayId: t.arg.int({ required: true }), today: t.arg.string({ required: true }), minutes: t.arg.int({ required: true }) },
		resolve: async (_root, { dayId, today, minutes }, ctx) => {
			await requireOn(ctx.access, 'shuttles.read', 'day', dayId);
			return lagebild(dayId, parseNow(today, minutes));
		}
	}),
	// Für „Person hinzufügen“: alle Namen des Jahrgangs (nur Namen) und wer zur gleichen Zeit schon
	// in einem anderen Shuttle sitzt oder abwesend ist. JSON: { id, name, busy, absent }[].
	shuttlePeople: t.field({
		type: 'JSON',
		args: { itemId: t.arg.int({ required: true }) },
		resolve: async (_root, { itemId }, ctx) => shuttlePeople((await requirePassengerOrEditor(ctx, itemId)).item)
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
			type: 'Int',
			args: { eventId: id(), name: t.arg.string({ required: true }), seats: id(), plate: t.arg.string() },
			resolve: async (_root, { eventId, ...input }, ctx) => {
				// Auch wer Fahrten plant, legt im Programmpunkt ein neues Fahrzeug an
				if (!can(ctx.access, 'schedule.edit', eventId)) requirePermission(ctx.access, 'shuttles.edit', eventId);
				return createVehicle(eventId, input);
			}
		}),
		updateVehicle: t.field({
			type: 'Boolean',
			// availableFrom/-Until: „2026-03-09T10:00“, leer = unbegrenzt, weggelassen = unverändert
			args: { id: id(), name: t.arg.string({ required: true }), seats: id(), plate: t.arg.string(), availableFrom: t.arg.string(), availableUntil: t.arg.string() },
			resolve: async (_root, { id, ...input }, ctx) => {
				await requireOn(ctx.access, 'shuttles.edit', 'vehicle', id);
				await updateVehicle(id, input);
				return true;
			}
		}),
		// Fahrten mit diesem Fahrzeug bleiben, nur ohne Fahrzeug.
		deleteVehicle: t.field({
			type: 'Boolean',
			args: { id: id() },
			resolve: async (_root, { id }, ctx) => {
				await requireOn(ctx.access, 'shuttles.edit', 'vehicle', id);
				await deleteVehicle(id);
				return true;
			}
		}),
		copyDayStarts: t.field({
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
			type: 'Boolean',
			args: { itemId: id(), departed: t.arg.boolean({ required: true }) },
			resolve: async (_root, { itemId, departed }, ctx) => {
				await requirePassengerOrEditor(ctx, itemId);
				await setDeparted(itemId, departed, ctx.email);
				tripChanged(itemId);
				return true;
			}
		}),
		setShuttleArrived: t.field({
			type: 'Boolean',
			args: { itemId: id(), arrived: t.arg.boolean({ required: true }) },
			resolve: async (_root, { itemId, arrived }, ctx) => {
				await requirePassengerOrEditor(ctx, itemId);
				await setArrived(itemId, arrived, ctx.email);
				tripChanged(itemId);
				return true;
			}
		}),
		// Verspätung melden darf, wer mitfährt. 0 = doch pünktlich.
		setShuttleDelay: t.field({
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
			type: 'Boolean',
			args: { itemId: id(), personId: id(), missed: t.arg.boolean({ required: true }) },
			resolve: async (_root, { itemId, personId, missed }, ctx) => {
				await requirePassengerOrEditor(ctx, itemId);
				await setMissed(itemId, personId, missed);
				tripChanged(itemId);
				return true;
			}
		}),
		// Leerfahrt vor einer Fahrt anlegen (Warnung „Leerfahrt fehlt“). Liefert die neue Programmpunkt-id.
		createTransfer: t.field({
			type: 'Int',
			args: { itemId: id() },
			resolve: async (_root, { itemId }, ctx) => {
				await requireOn(ctx.access, 'schedule.edit', 'item', itemId);
				return createTransfer(itemId, ctx.email);
			}
		}),
		muteWarning: t.field({
			type: 'Boolean',
			args: { eventId: id(), key: t.arg.string({ required: true }), muted: t.arg.boolean({ required: true }) },
			resolve: async (_root, { eventId, key, muted }, ctx) => {
				requirePermission(ctx.access, 'shuttles.edit', eventId);
				await muteWarning(eventId, key, muted, ctx.email);
				return true;
			}
		}),
		setShuttleLateMinutes: t.field({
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
			type: 'Boolean',
			args: { itemId: id(), personId: id(), assigned: t.arg.boolean({ required: true }) },
			resolve: async (_root, { itemId, personId, assigned }, ctx) => {
				const a = await requirePassengerOrEditor(ctx, itemId);
				if (!assigned && !a.editor) error(403, DENIED);
				await requirePeopleOfEvent([personId], a.item.eventId);
				if (assigned) await addPassengerLive(itemId, personId);
				else await setAssignment(itemId, personId, false);
				await touchItem(itemId, ctx.email);
				tripChanged(itemId);
				return true;
			}
		})
	};
});
