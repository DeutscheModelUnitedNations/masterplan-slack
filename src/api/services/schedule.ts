import { error } from '@sveltejs/kit';
import { and, asc, eq, inArray, sql } from 'drizzle-orm';
import { bestSlackMatch, matchQuality } from '$lib/matching';
import { timeLabel, type MessageEntry, type Person, type ScheduleDay, type ScheduleItem, type SlackUser } from '$lib/types';
import { indexLocations, locationAddress, locationCoords } from '$lib/locations';
import { DEFAULT_SHUTTLE_DETAIL, SHUTTLE_DETAILS, isShuttle, itemLocationLabel, shuttleDetailText, type ShuttleDetail } from '$lib/shuttles';
import { parsePlan, planChanges, type PlanRow } from '$lib/planChanges';
import { db, schema, type Executor } from '$api/db/db';
import { listPeople } from './people';

const { locations, sentPlans, scheduleAssignments, scheduleDays, scheduleItems } = schema;

// ---- Tage -------------------------------------------------------------------

function normalizeDate(date: unknown): string | null {
	return typeof date === 'string' && /^\d{4}-\d{2}-\d{2}$/.test(date) ? date : null;
}

function requireLabel(label: unknown): string {
	const l = typeof label === 'string' ? label.trim() : '';
	if (!l) error(400, 'Bezeichnung fehlt.');
	return l;
}

// Datierte Tage chronologisch, undatierte danach in Anlage-Reihenfolge.
export async function listDays(eventId: number, q: Executor = db): Promise<ScheduleDay[]> {
	return q
		.select({ id: scheduleDays.id, eventId: scheduleDays.eventId, label: scheduleDays.label, date: scheduleDays.date, sortOrder: scheduleDays.sortOrder, planning: scheduleDays.planning })
		.from(scheduleDays)
		.where(eq(scheduleDays.eventId, eventId))
		.orderBy(sql`${scheduleDays.date} asc nulls last`, asc(scheduleDays.sortOrder), asc(scheduleDays.id));
}

export async function getDay(id: number): Promise<ScheduleDay> {
	const [day] = await db.select().from(scheduleDays).where(eq(scheduleDays.id, id));
	if (!day) error(404, 'Tag nicht gefunden.');
	return day;
}

export async function createDay(eventId: number, label: unknown, date: unknown, q: Executor = db, planning = false): Promise<ScheduleDay> {
	const [row] = await q
		.insert(scheduleDays)
		.values({
			eventId,
			label: requireLabel(label),
			date: normalizeDate(date),
			planning,
			sortOrder: sql`(select coalesce(max(${scheduleDays.sortOrder}), -1) + 1 from ${scheduleDays} where ${scheduleDays.eventId} = ${eventId})`
		})
		.returning();
	return row;
}

export async function updateDay(id: number, label: unknown, date: unknown): Promise<void> {
	await db.update(scheduleDays).set({ label: requireLabel(label), date: normalizeDate(date) }).where(eq(scheduleDays.id, id));
}

export async function setDayPlanning(id: number, planning: boolean): Promise<void> {
	await db.update(scheduleDays).set({ planning }).where(eq(scheduleDays.id, id));
}

export async function deleteDay(id: number): Promise<void> {
	await db.delete(scheduleDays).where(eq(scheduleDays.id, id));
}

// ---- Uhrzeiten ----------------------------------------------------------------

// "9:00", "09:00", "09:00:00" -> "09:00"; leer -> null; alles andere ist ein Fehler.
export function parseTime(value: unknown): string | null {
	const s = typeof value === 'string' ? value.trim() : '';
	if (!s) return null;
	const m = /^(\d{1,2})[:.](\d{2})(?::\d{2})?$/.exec(s);
	if (!m || Number(m[1]) > 23 || Number(m[2]) > 59) error(400, `Ungültige Uhrzeit: ${s}`);
	return `${m[1].padStart(2, '0')}:${m[2]}`;
}

const hhmm = (t: string | null) => (t ? t.slice(0, 5) : null);
const note = (value: unknown) => (typeof value === 'string' && value.trim() ? value.trim() : null);

// ---- Programmpunkte + Zuordnungen -------------------------------------------

export async function listItems(dayIds: number[], q: Executor = db): Promise<ScheduleItem[]> {
	if (dayIds.length === 0) return [];
	const rows = await q
		.select({ item: scheduleItems, location: locations })
		.from(scheduleItems)
		.leftJoin(locations, eq(locations.id, scheduleItems.locationId))
		.where(inArray(scheduleItems.dayId, dayIds))
		.orderBy(asc(scheduleItems.sortOrder), asc(scheduleItems.id));
	if (rows.length === 0) return [];
	// Für Pfad und geerbte Koordinaten. ponytail: ganze Ortstabelle, nur die Vorfahren laden, falls sie groß wird.
	const index = indexLocations(await q.select().from(locations));
	const assignments = await q
		.select()
		.from(scheduleAssignments)
		.where(
			inArray(
				scheduleAssignments.itemId,
				rows.map((r) => r.item.id)
			)
		);
	return rows.map(({ item, location }) => ({
		id: item.id,
		dayId: item.dayId,
		time: hhmm(item.time),
		endTime: hhmm(item.endTime),
		timeNote: item.timeNote,
		title: item.title,
		locationId: item.locationId,
		location: location && { ...location, ...(locationCoords(location.id, index) ?? {}), address: locationAddress(location.id, index) },
		fromLocationId: item.fromLocationId,
		shuttleDetail: item.shuttleDetail,
		locationLabel: itemLocationLabel(item, index),
		teamInfo: item.teamInfo,
		sortOrder: item.sortOrder,
		personIds: assignments.filter((a) => a.itemId === item.id).map((a) => a.personId),
		driverIds: assignments.filter((a) => a.itemId === item.id && a.driver).map((a) => a.personId),
		departedAt: item.departedAt,
		arrivedAt: item.arrivedAt,
		delayMinutes: item.delayMinutes,
		missedIds: assignments.filter((a) => a.itemId === item.id && a.missed).map((a) => a.personId),
		addedIds: assignments.filter((a) => a.itemId === item.id && a.addedLive).map((a) => a.personId)
	}));
}

export interface ItemInput {
	time?: unknown;
	endTime?: unknown;
	timeNote?: unknown;
	title?: unknown;
	locationId?: number | null;
	fromLocationId?: number | null;
	shuttleDetail?: unknown;
	teamInfo?: unknown;
}

function itemValues(input: ItemInput) {
	const title = typeof input.title === 'string' ? input.title.trim() : '';
	if (!title) error(400, 'Programmpunkt fehlt.');
	const fromLocationId = input.fromLocationId || null;
	if (fromLocationId != null && !input.locationId) error(400, 'Ein Shuttle braucht ein Ziel (Ort).');
	if (fromLocationId != null && fromLocationId === input.locationId) error(400, 'Start und Ziel des Shuttles sind gleich.');
	const shuttleDetail = (input.shuttleDetail ?? DEFAULT_SHUTTLE_DETAIL) as ShuttleDetail;
	if (!SHUTTLE_DETAILS.some((d) => d.id === shuttleDetail)) error(400, 'Unbekannte Shuttle-Auswahl.');
	return {
		time: parseTime(input.time),
		endTime: parseTime(input.endTime),
		timeNote: note(input.timeNote),
		title,
		locationId: input.locationId || null,
		fromLocationId,
		shuttleDetail,
		teamInfo: Boolean(input.teamInfo)
	};
}

export async function createItem(day: Pick<ScheduleDay, 'id' | 'eventId'>, input: ItemInput, q: Executor = db, sortOrder?: number): Promise<number> {
	const [row] = await q
		.insert(scheduleItems)
		.values({
			...itemValues(input),
			dayId: day.id,
			eventId: day.eventId,
			sortOrder: sortOrder ?? sql`(select coalesce(max(${scheduleItems.sortOrder}), -1) + 1 from ${scheduleItems} where ${scheduleItems.dayId} = ${day.id})`
		})
		.returning({ id: scheduleItems.id });
	return row.id;
}

// Wiederkehrende Programmpunkte: derselbe Punkt wird 1:1 auf mehreren Tagen angelegt, statt ein
// eigenes Wiederholungsregel-Modell einzuführen.
export async function createItemOnDays(days: Pick<ScheduleDay, 'id' | 'eventId'>[], input: ItemInput): Promise<number[]> {
	return db.transaction(async (tx) => {
		const ids: number[] = [];
		for (const day of days) ids.push(await createItem(day, input, tx));
		return ids;
	});
}

// dayId: Punkt auf einen anderen Tag derselben Veranstaltung verschieben.
export async function updateItem(id: number, dayId: number, input: ItemInput): Promise<void> {
	const values = itemValues(input);
	// Die gemeldete Verspätung galt der alten Uhrzeit.
	const sameTime = sql`${scheduleItems.time} is not distinct from ${values.time}::time and ${scheduleItems.endTime} is not distinct from ${values.endTime}::time and ${scheduleItems.dayId} = ${dayId}`;
	await db
		.update(scheduleItems)
		.set({ ...values, dayId, delayMinutes: sql`case when ${sameTime} then ${scheduleItems.delayMinutes} else 0 end` })
		.where(eq(scheduleItems.id, id));
}

export async function deleteItem(id: number): Promise<void> {
	await db.delete(scheduleItems).where(eq(scheduleItems.id, id));
}

// driver weggelassen: bestehende Markierung bleibt (bzw. neu: keine Fahrer:in).
export async function setAssignment(itemId: number, personId: number, assigned: boolean, driver?: boolean | null): Promise<void> {
	if (assigned && driver != null)
		await db
			.insert(scheduleAssignments)
			.values({ itemId, personId, driver })
			.onConflictDoUpdate({ target: [scheduleAssignments.itemId, scheduleAssignments.personId], set: { driver } });
	else if (assigned) await db.insert(scheduleAssignments).values({ itemId, personId }).onConflictDoNothing();
	else await db.delete(scheduleAssignments).where(and(eq(scheduleAssignments.itemId, itemId), eq(scheduleAssignments.personId, personId)));
}

// ---- Nachrichten aus dem Zeitplan bauen -------------------------------------

function formatMessageBody(items: ScheduleItem[], people: Person[], showTeamColumn: boolean, personId: number): string {
	const peopleById = new Map(people.map((p) => [p.id, p.name]));
	const title = (item: ScheduleItem) => {
		const extra = isShuttle(item) ? shuttleDetailText(item, personId, item.shuttleDetail, (id) => peopleById.get(id)) : '';
		return extra ? `${item.title || 'Shuttle'} (${extra})` : item.title || '-';
	};
	const header = ['Uhrzeit', 'Programmpunkt', 'Ort', ...(showTeamColumn ? ['Team'] : [])];
	const rows = items.map((item) => {
		const team =
			showTeamColumn && item.teamInfo ? `(${item.personIds.map((id) => peopleById.get(id)).filter(Boolean).join(',')})` : '';
		return [timeLabel(item) || '-', title(item), item.locationLabel || '-', ...(showTeamColumn ? [team] : [])];
	});
	return [header.join('\t'), ...rows.map((r) => r.join('\t'))].join('\n');
}

function formatDateDE(iso: string): string {
	const [y, m, d] = iso.split('-');
	return `${d}.${m}.${y}`;
}

const planRows = (items: ScheduleItem[], personId: number, nameOf: Map<number, string>): PlanRow[] =>
	items.map((i) => ({
		id: i.id,
		time: timeLabel(i),
		title: i.title,
		location: i.locationLabel ?? '',
		// Nur, wenn die Nachricht die Fahrer:innen nennt
		drivers: isShuttle(i) && shuttleDetailText(i, personId, i.shuttleDetail, () => 'x').startsWith('Fahrer:') ? i.driverIds.map((id) => nameOf.get(id)).filter(Boolean).join(', ') : ''
	}));

// Nach erfolgreichem Versand: was die Person jetzt kennt.
export async function rememberSentPlan(personId: number, dayId: number, test: boolean, plan: string): Promise<void> {
	const rows = parsePlan(plan);
	if (!rows) return;
	await db
		.insert(sentPlans)
		.values({ personId, dayId, test, rows })
		.onConflictDoUpdate({ target: [sentPlans.personId, sentPlans.dayId, sentPlans.test], set: { rows, sentAt: sql`now()` } });
}

// changesSince: nur Personen, deren Plan sich seit dem letzten (Test- bzw. echten) Versand geändert hat.
export async function buildMessagesForDay(dayId: number, slackUsers: SlackUser[], changesSince?: 'test' | 'live'): Promise<MessageEntry[]> {
	const day = await getDay(dayId);
	const [items, people] = await Promise.all([listItems([dayId]), listPeople(day.eventId)]);
	const showTeamColumn = items.some((i) => i.teamInfo);

	const nameOf = new Map(people.map((p) => [p.id, p.name]));
	const sent = changesSince
		? new Map(
				(
					await db
						.select()
						.from(sentPlans)
						.where(and(eq(sentPlans.dayId, dayId), eq(sentPlans.test, changesSince === 'test')))
				).map((s) => [s.personId, s.rows])
			)
		: null;

	return people.flatMap((person) => {
		const relevantItems = items.filter((i) => i.personIds.includes(person.id));
		const plan = planRows(relevantItems, person.id, nameOf);
		const before = sent?.get(person.id);
		const changes = before ? planChanges(before, plan) : '';
		if (sent && (before ? !changes : plan.length === 0)) return [];
		const bm = bestSlackMatch(person.name, slackUsers);
		return {
			personId: person.id,
			kind: !sent ? 'plan' : before ? 'changes' : 'new',
			plan: JSON.stringify(plan),
			personName: person.name,
			nameSlack: bm.name,
			matchScore: bm.score,
			matchQuality: matchQuality(bm.score),
			nItems: relevantItems.length,
			include: true,
			messageHead: `${before ? 'Änderungen im Zeitplan' : 'Zeitplan'} für ${person.name}\nTag: ${day.label}${day.date ? ` (${formatDateDE(day.date)})` : ''}`,
			messageBody: before ? changes : formatMessageBody(relevantItems, people, showTeamColumn, person.id)
		} satisfies MessageEntry;
	});
}

// ---- „Mein Plan“ --------------------------------------------------------------

export interface PersonalScheduleDay {
	day: ScheduleDay;
	items: ScheduleItem[];
}

export async function getPersonalSchedule(personId: number, eventId: number): Promise<PersonalScheduleDay[]> {
	const days = (await listDays(eventId)).filter((d) => !d.planning);
	const items = (await listItems(days.map((d) => d.id))).filter((i) => i.personIds.includes(personId));
	return days.map((day) => ({ day, items: items.filter((i) => i.dayId === day.id) })).filter((d) => d.items.length > 0);
}
