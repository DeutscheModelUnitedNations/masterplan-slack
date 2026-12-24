// Shuttles: Startorte pro Tag, Status (losgefahren/angekommen/nicht mitgefahren), Lagebild.
import { error } from '@sveltejs/kit';
import { and, eq, inArray, isNull, or, sql } from 'drizzle-orm';
import { indexLocations, locationCoords, sameOrNested } from '#lib/locations.ts';
import { can, type Access } from '#lib/permissions.ts';
import {
	PLANNING_KINDS,
	createSituation,
	missingTransfer,
	situation,
	transferDriver,
	type DayInput,
	type Now,
	type Position,
	type Warning
} from '#lib/positions.ts';
import { availability } from '#lib/presence.ts';
import { sendChecks } from '#lib/sendChecks.ts';
import { isShuttle, overlaps, type VehicleTrip } from '#lib/shuttles.ts';
import { parseMinutes, formatMinutes } from '#lib/utils/dates.ts';
import { drivingRoute } from './routing';
import { VEHICLE_ICONS, type ScheduleItem, type VehicleIcon } from '#lib/types.ts';
import { db, schema } from '#api/db/db.ts';
import { listPeople } from './people';
import { getDay, listDays, listItems } from './schedule';
import { viewerOf } from './ownership';
import { slackReach, type SlackReach } from './shuttleBot';

const {
	events,
	locations,
	mutedWarnings,
	people,
	personDayStarts,
	scheduleAssignments,
	scheduleItems,
	vehicles
} = schema;

// Alle Personen müssen zum Jahrgang der Veranstaltung gehören.
export async function requirePeopleOfEvent(personIds: number[], eventId: number): Promise<void> {
	if (personIds.length === 0) return;
	const { editionId } = await viewerOf(eventId);
	const rows = await db
		.select({ id: people.id })
		.from(people)
		.where(and(inArray(people.id, personIds), eq(people.editionId, editionId)));
	if (rows.length !== new Set(personIds).size)
		error(400, 'Mindestens eine Person gehört zu einem anderen Jahrgang.');
}

// Ohne inzwischen gelöschte Personen: Ein offener Programmpunkt kennt sie noch.
export async function withoutDeleted<T extends { id: number }>(persons: T[]): Promise<T[]> {
	if (!persons.length) return persons;
	const rows = await db
		.select({ id: people.id })
		.from(people)
		.where(
			inArray(
				people.id,
				persons.map((p) => p.id)
			)
		);
	return persons.filter((p) => rows.some((r) => r.id === p.id));
}

// ---- Startorte --------------------------------------------------------------------

// locationId null: Startort entfernen (dann gilt das Ende des Vortags).
export async function setDayStarts(
	dayId: number,
	personIds: number[],
	locationId: number | null
): Promise<void> {
	if (personIds.length === 0) return;
	if (locationId == null) {
		await db
			.delete(personDayStarts)
			.where(and(eq(personDayStarts.dayId, dayId), inArray(personDayStarts.personId, personIds)));
		return;
	}
	await db
		.insert(personDayStarts)
		.values(personIds.map((personId) => ({ personId, dayId, locationId })))
		.onConflictDoUpdate({
			target: [personDayStarts.personId, personDayStarts.dayId],
			set: { locationId }
		});
}

// Ersetzt alle Startorte von `toDayId` durch die von `fromDayId`.
export async function copyDayStarts(fromDayId: number, toDayId: number): Promise<void> {
	if (fromDayId === toDayId) error(400, 'Bitte einen anderen Tag wählen.');
	const [from, to] = await Promise.all([getDay(fromDayId), getDay(toDayId)]);
	if (from.eventId !== to.eventId)
		error(400, 'Die beiden Tage gehören zu verschiedenen Veranstaltungen.');
	await db.transaction(async (tx) => {
		await tx.delete(personDayStarts).where(eq(personDayStarts.dayId, toDayId));
		const rows = await tx
			.select()
			.from(personDayStarts)
			.where(eq(personDayStarts.dayId, fromDayId));
		if (rows.length)
			await tx
				.insert(personDayStarts)
				.values(
					rows.map((r) => ({ personId: r.personId, dayId: toDayId, locationId: r.locationId }))
				);
	});
}

// ---- Status -----------------------------------------------------------------------
// Wer was darf, entscheidet shuttleAccess: shuttles.edit alles, Eingeteilte (über die exakt
// hinterlegte Login-E-Mail, wie „Mein Plan“) ihr eigenes Shuttle, nur keine Personen entfernen. Beim
// Klick in Slack zählt auch das gespeicherte Slack-Konto, aber nur für die eigene Fahrt, nie für Rollen.

export interface ShuttleAccess {
	item: typeof scheduleItems.$inferSelect;
	editor: boolean;
	passenger: boolean;
	// Wer fährt mit: E-Mail oder, ohne eine, der Name
	passengerName: string | null;
}

export async function shuttleAccess(
	email: string | null,
	access: Access,
	itemId: number,
	slack?: { workspace: string; userId: string }
): Promise<ShuttleAccess> {
	const [item] = await db.select().from(scheduleItems).where(eq(scheduleItems.id, itemId));
	if (!item || item.fromLocationId == null) error(404, 'Fahrt nicht gefunden.');
	// Im Planungsmodus gibt es die Fahrt nur fürs Orga-Team.
	const { planning } = await getDay(item.dayId);
	const mine =
		(email || slack) &&
		!planning &&
		(!access.onlyEvents || access.onlyEvents.includes(item.eventId))
			? await db
					.select({ name: people.name, email: people.email })
					.from(scheduleAssignments)
					.innerJoin(people, eq(people.id, scheduleAssignments.personId))
					.where(
						and(
							eq(scheduleAssignments.itemId, itemId),
							or(
								email ? eq(people.email, email.trim().toLowerCase()) : undefined,
								slack
									? and(
											eq(people.slackId, slack.userId),
											eq(people.slackWorkspace, slack.workspace)
										)
									: undefined
							)
						)
					)
			: [];
	const own = mine.find((p) => p.email === email?.trim().toLowerCase()) ?? mine[0];
	return {
		item,
		editor: can(access, 'shuttles.edit', item.eventId),
		passenger: mine.length > 0,
		passengerName: own?.email ?? own?.name ?? null
	};
}

// Zurücknehmen von „losgefahren“ nimmt auch „angekommen“ zurück; „angekommen“ setzt „losgefahren“ mit.
export async function setDeparted(
	itemId: number,
	on: boolean,
	email: string | null
): Promise<void> {
	await db
		.update(scheduleItems)
		.set(
			on
				? {
						departedAt: sql`coalesce(${scheduleItems.departedAt}, now())`,
						departedBy: sql`coalesce(${scheduleItems.departedBy}, ${email})`
					}
				: { departedAt: null, departedBy: null, arrivedAt: null, arrivedBy: null }
		)
		.where(eq(scheduleItems.id, itemId));
}

export async function setArrived(itemId: number, on: boolean, email: string | null): Promise<void> {
	await db
		.update(scheduleItems)
		.set(
			on
				? {
						departedAt: sql`coalesce(${scheduleItems.departedAt}, now())`,
						departedBy: sql`coalesce(${scheduleItems.departedBy}, ${email})`,
						// Bestätigen mehrere, zählt die erste Ankunft.
						arrivedAt: sql`coalesce(${scheduleItems.arrivedAt}, now())`,
						arrivedBy: sql`coalesce(${scheduleItems.arrivedBy}, ${email})`
					}
				: { arrivedAt: null, arrivedBy: null }
		)
		.where(eq(scheduleItems.id, itemId));
}

// Minuten gegenüber dem Plan (nicht zusätzlich): melden es mehrere, addiert sich nichts.
export async function setDelay(itemId: number, minutes: number): Promise<void> {
	if (!Number.isInteger(minutes) || minutes < 0 || minutes > 240)
		error(400, 'Bitte 0 bis 240 Minuten.');
	const rows = await db
		.update(scheduleItems)
		.set({ delayMinutes: minutes })
		.where(and(eq(scheduleItems.id, itemId), isNull(scheduleItems.arrivedAt)))
		.returning({ id: scheduleItems.id });
	if (rows.length === 0) error(400, 'Die Fahrt ist schon angekommen.');
}

export async function setMissed(itemId: number, personId: number, missed: boolean): Promise<void> {
	const rows = await db
		.update(scheduleAssignments)
		.set({ missed })
		.where(and(eq(scheduleAssignments.itemId, itemId), eq(scheduleAssignments.personId, personId)))
		.returning({ id: scheduleAssignments.id });
	if (rows.length === 0) error(404, 'Die Person ist nicht in dieser Fahrt.');
}

export async function listShuttles(dayId: number): Promise<ScheduleItem[]> {
	return (await listItems([dayId])).filter(isShuttle);
}

// Alle Namen des Jahrgangs (für „Person hinzufügen“ durch Eingeteilte - nur Namen) und, wer zur
// gleichen Zeit schon in einem anderen Shuttle sitzt oder die ganze Fahrt über abwesend ist.
export async function shuttlePeople(
	item: ShuttleAccess['item']
): Promise<
	{ id: number; name: string; busy: string | null; absent: boolean; noDriving: boolean }[]
> {
	const [persons, others, day] = await Promise.all([
		listPeople(item.eventId),
		listShuttles(item.dayId),
		getDay(item.dayId)
	]);
	const self = { time: item.time?.slice(0, 5) ?? null, endTime: item.endTime?.slice(0, 5) ?? null };
	const busy = new Map<number, string>();
	for (const other of others) {
		if (other.id === item.id || !overlaps(self, other)) continue;
		for (const p of other.personIds)
			if (!busy.has(p))
				busy.set(p, `${other.time ?? ''} ${other.locationLabel ?? other.title}`.trim());
	}
	return persons.map((p) => ({
		id: p.id,
		name: p.name,
		busy: busy.get(p.id) ?? null,
		absent: availability(p.presences, day.date, self.time, self.endTime) === 'away',
		noDriving: p.noDriving
	}));
}

// ---- Lagebild ---------------------------------------------------------------------

export interface Lagebild {
	lateMinutes: number;
	positions: ({ personId: number } & Position)[];
	// Tagesbeginn laut Plan, für den Tagesverlauf
	starts: { personId: number; locationId: number | null }[];
	warnings: (Warning & { muted: boolean })[];
	shuttles: ScheduleItem[];
	slack: SlackReach;
}

export function parseNow(date: unknown, minutes: unknown): Now {
	if (typeof date !== 'string' || !/^\d{4}-\d{2}-\d{2}$/.test(date))
		error(400, 'Ungültiges Datum.');
	const m = Number(minutes);
	if (!Number.isInteger(m) || m < 0 || m > 24 * 60) error(400, 'Ungültige Uhrzeit.');
	return { date, minutes: m };
}

// Ganze Veranstaltung laden: der Tagesbeginn hängt am Ende des Vortags.
// ponytail: alles pro Abruf neu berechnet; bei vielen hundert Personen und Polling ggf. cachen.
export async function loadSituation(dayId: number, now: Now) {
	const { eventId } = await getDay(dayId);
	const { input, index, persons, mutes, event, items } = await loadPlan(eventId);
	const dayItems = items.filter((i) => i.dayId === dayId);
	const muted = new Set(mutes.map((m) => m.key));
	const {
		positions,
		starts: dayStarts,
		warnings
	} = situation(input, dayId, persons, index, now, event.lateMinutes);
	return {
		eventId,
		persons,
		index,
		dayItems,
		lateMinutes: event.lateMinutes,
		positions,
		dayStarts,
		warnings: warnings.map((w) => ({ ...w, muted: muted.has(w.key) }))
	};
}

// Was vor dem Slack-Versand eines Tages noch offen ist (#lib/sendChecks); nur Planung, nichts Aktuelles.
export async function openSendChecks(dayId: number) {
	const day = await getDay(dayId);
	const { dayItems, persons, warnings } = await loadSituation(dayId, { date: '', minutes: 0 });
	return sendChecks(
		day,
		dayItems,
		persons,
		warnings.filter((w) => !w.muted && PLANNING_KINDS.includes(w.kind))
	);
}

// Alle Tage der Veranstaltung als Eingabe fürs Lagebild (positions.ts)
async function loadPlan(eventId: number) {
	const days = await listDays(eventId);
	const dayIds = days.map((d) => d.id);
	const [items, starts, persons, mutes, [event], allLocations] = await Promise.all([
		listItems(dayIds),
		db.select().from(personDayStarts).where(inArray(personDayStarts.dayId, dayIds)),
		listPeople(eventId),
		db
			.select({ key: mutedWarnings.key })
			.from(mutedWarnings)
			.where(eq(mutedWarnings.eventId, eventId)),
		db
			.select({ lateMinutes: events.shuttleLateMinutes })
			.from(events)
			.where(eq(events.id, eventId)),
		db.select().from(locations)
	]);
	const input: DayInput[] = days.map((d) => ({
		id: d.id,
		date: d.date,
		items: items.filter((i) => i.dayId === d.id),
		starts: new Map(starts.filter((s) => s.dayId === d.id).map((s) => [s.personId, s.locationId]))
	}));
	return { input, index: indexLocations(allLocations), persons, items, mutes, event };
}

// Leerfahrt vor einer Fahrt anlegen: vom Standort des Fahrzeugs zum Start, Ankunft = Abfahrt der Fahrt,
// Abfahrt = Ankunft minus Fahrtzeit (ohne Route 30 Minuten). Fahrer*in siehe transferDriver.
// Entwurf der fehlenden Leerfahrt vor einer Fahrt (Warnung „Leerfahrt fehlt“): angelegt wird erst im Dialog.
export interface TransferDraft {
	dayId: number;
	title: string;
	time: string;
	endTime: string | null;
	fromLocationId: number;
	locationId: number | null;
	vehicleId: number;
	personIds: number[];
	driverIds: number[];
}
export async function transferDraft(itemId: number): Promise<TransferDraft> {
	const [{ eventId }] = await db
		.select({ eventId: schema.scheduleDays.eventId })
		.from(schema.scheduleItems)
		.innerJoin(schema.scheduleDays, eq(schema.scheduleDays.id, schema.scheduleItems.dayId))
		.where(eq(schema.scheduleItems.id, itemId));
	const { input, index, persons } = await loadPlan(eventId);
	const m = missingTransfer(input, index, itemId);
	if (!m) error(409, 'Für diese Fahrt fehlt keine Leerfahrt (mehr).');
	const arrive = parseMinutes(m.next.time)!;
	const a = locationCoords(m.at, index);
	const b = locationCoords(m.next.fromLocationId!, index);
	const route = a && b ? await drivingRoute(a, b).catch(() => null) : null;
	// Wie „Als Ankunft übernehmen“: auf 5 Minuten aufgerundet
	const drive = route ? Math.ceil(route.duration / 300) * 5 : 30;
	// Frühestens, wenn die Fahrt davor angekommen ist (am selben Tag, nicht über Mitternacht)
	const lastEnd =
		m.last.date === m.day.date
			? parseMinutes(
					m.last.endTime && m.last.endTime >= (m.last.time ?? '') ? m.last.endTime : m.last.time
				)
			: null;
	const leave = Math.min(arrive, Math.max(0, arrive - drive, lastEnd ?? 0));
	const s = createSituation(input, index);
	const noDriving = new Set(persons.filter((p) => p.noDriving).map((p) => p.id));
	const lastTrip = input.flatMap((d) => d.items).find((i) => i.id === m.last.id);
	// Fahrer*in der nächsten Fahrt, dann die der letzten; geprüft wird der Ort zur Abfahrt der Leerfahrt
	const driver = transferDriver(
		s,
		m.idx,
		[...(m.next.driverIds ?? []), ...(lastTrip?.driverIds ?? [])],
		m.at,
		leave,
		index,
		noDriving
	);
	const people = driver == null ? [] : [driver];
	return {
		dayId: m.day.id,
		title: 'Leerfahrt',
		time: formatMinutes(leave),
		endTime: m.next.time,
		fromLocationId: m.at!,
		locationId: m.next.fromLocationId,
		vehicleId: m.vehicle.id,
		personIds: people,
		driverIds: people
	};
}

// Wer ist laut Lagebild gerade am Startort des Shuttles? Ohne Ortsnamen, weil alle Eingeteilten das sehen.
export async function whoIsHere(
	item: ShuttleAccess['item'],
	now: Now
): Promise<Map<number, 'here' | 'away' | 'unknown'>> {
	const { positions, index } = await loadSituation(item.dayId, now);
	return new Map(
		[...positions].map(([id, p]) => [
			id,
			p.kind === 'unknown'
				? 'unknown'
				: p.kind === 'at' && sameOrNested(p.locationId, item.fromLocationId!, index)
					? 'here'
					: 'away'
		])
	);
}

export async function lagebild(dayId: number, now: Now): Promise<Lagebild> {
	const { eventId, persons, dayItems, lateMinutes, positions, dayStarts, warnings } =
		await loadSituation(dayId, now);
	const shuttles = dayItems.filter(isShuttle);
	return {
		lateMinutes,
		positions: [...positions].map(([personId, pos]) => ({ personId, ...pos })),
		starts: [...dayStarts].map(([personId, locationId]) => ({ personId, locationId })),
		warnings,
		shuttles,
		slack: await slackReach(eventId, persons, shuttles)
	};
}

// „Person hinzufügen“ (Eingeteilte/Shuttle-Rolle): markiert als nachträglich; schon Eingeplante bleiben unverändert.
export async function addPassengerLive(itemId: number, personId: number): Promise<void> {
	await db
		.insert(scheduleAssignments)
		.values({ itemId, personId, addedLive: true })
		.onConflictDoNothing();
}

export async function muteWarning(
	eventId: number,
	key: unknown,
	muted: boolean,
	email: string | null
): Promise<void> {
	if (typeof key !== 'string' || !key || key.length > 2000) error(400, 'Ungültige Warnung.');
	if (muted)
		await db.insert(mutedWarnings).values({ eventId, key, mutedBy: email }).onConflictDoNothing();
	else
		await db
			.delete(mutedWarnings)
			.where(and(eq(mutedWarnings.eventId, eventId), eq(mutedWarnings.key, key)));
}

// ---- Fahrzeuge ----
type VehicleInput = {
	name: unknown;
	seats: unknown;
	plate?: unknown;
	availableFrom?: unknown;
	availableUntil?: unknown;
	icon?: unknown;
};
// „2026-03-09T10:00“ oder leer; undefined = nicht ändern
function moment(v: unknown, label: string): string | null | undefined {
	if (v === undefined) return undefined;
	if (v == null || v === '') return null;
	if (typeof v !== 'string' || !/^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}$/.test(v))
		error(400, `${label}: Datum und Uhrzeit, z. B. 2026-03-09T10:00.`);
	return v;
}
function vehicleValues(input: VehicleInput) {
	const name = typeof input.name === 'string' ? input.name.trim() : '';
	if (!name) error(400, 'Das Fahrzeug braucht einen Namen.');
	const seats = Number(input.seats);
	if (!Number.isInteger(seats) || seats < 1 || seats > 99) error(400, 'Sitzplätze: 1 bis 99.');
	const availableFrom = moment(input.availableFrom, 'Verfügbar ab');
	const availableUntil = moment(input.availableUntil, 'Verfügbar bis');
	if (availableFrom && availableUntil && availableFrom >= availableUntil)
		error(400, '„Verfügbar bis“ muss nach „Verfügbar ab“ liegen.');
	if (input.icon != null && !Object.hasOwn(VEHICLE_ICONS, String(input.icon)))
		error(400, `Symbol: eins von ${Object.keys(VEHICLE_ICONS).join(', ')}.`);
	return {
		name,
		seats,
		...(input.plate !== undefined && { plate: String(input.plate ?? '').trim() || null }),
		...(input.icon != null && { icon: input.icon as VehicleIcon }),
		...(availableFrom !== undefined && { availableFrom }),
		...(availableUntil !== undefined && { availableUntil })
	};
}
// Alle Fahrten mit Fahrzeug in einer Veranstaltung (Tage mit Datum), für „wo steht es, ist es frei“.
// Tage in Planung nur mit `planning`: Die sieht nur, wer plant.
export async function vehicleTrips(eventId: number, planning = false): Promise<VehicleTrip[]> {
	const i = schema.scheduleItems;
	const d = schema.scheduleDays;
	const rows = await db
		.select({
			id: i.id,
			vehicleId: i.vehicleId,
			date: d.date,
			time: i.time,
			endTime: i.endTime,
			fromLocationId: i.fromLocationId,
			locationId: i.locationId,
			title: i.title,
			planning: d.planning,
			driverIds: sql<
				number[]
			>`coalesce((select array_agg(a.person_id) from ${schema.scheduleAssignments} a where a.item_id = ${i.id} and a.driver), '{}')`
		})
		.from(i)
		.innerJoin(d, eq(d.id, i.dayId))
		.where(
			and(
				eq(d.eventId, eventId),
				planning ? undefined : eq(d.planning, false),
				sql`${i.vehicleId} is not null`,
				sql`${d.date} is not null`
			)
		);
	const hhmm = (t: string | null) => (t ? t.slice(0, 5) : null);
	return rows.map((r) => ({
		...r,
		vehicleId: r.vehicleId!,
		date: r.date!,
		time: hhmm(r.time),
		endTime: hhmm(r.endTime)
	}));
}

export async function createVehicle(eventId: number, input: VehicleInput): Promise<number> {
	const [row] = await db
		.insert(vehicles)
		.values({ eventId, ...vehicleValues(input) })
		.returning({ id: vehicles.id });
	return row.id;
}
export async function updateVehicle(id: number, input: VehicleInput): Promise<void> {
	await db.update(vehicles).set(vehicleValues(input)).where(eq(vehicles.id, id));
}
export async function deleteVehicle(id: number): Promise<void> {
	await db.delete(vehicles).where(eq(vehicles.id, id));
}

export async function setLateMinutes(eventId: number, minutes: number): Promise<void> {
	if (!Number.isInteger(minutes) || minutes < 0 || minutes > 240)
		error(400, 'Bitte 0 bis 240 Minuten.');
	await db.update(events).set({ shuttleLateMinutes: minutes }).where(eq(events.id, eventId));
}
