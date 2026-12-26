import type { Chore } from '#lib/chores.ts';
import { error } from '@sveltejs/kit';
import { and, asc, eq, inArray, notInArray, sql } from 'drizzle-orm';
import { slackMatch } from '#lib/matching.ts';
import {
	timeLabel,
	vehicleEmoji,
	type MessageEntry,
	type Person,
	type ScheduleDay,
	type ScheduleItem,
	type SlackUser
} from '#lib/types.ts';
import { indexLocations, locationAddress, locationCoords } from '#lib/locations.ts';
import {
	DEFAULT_SHUTTLE_DETAIL,
	SHUTTLE_DETAILS,
	isShuttle,
	itemLocationLabel,
	shuttleDetailText,
	splitTitle,
	type ShuttleDetail
} from '#lib/shuttles.ts';
import { sameState, type ItemConflict, type ItemState } from '#lib/itemState.ts';
import { parsePlan, planChanges, type PlanRow } from '#lib/planChanges.ts';
import { db, schema, type Executor } from '#api/db/db.ts';
import { listPeople } from './people';
import { describeItem, itemSnapshot, record, trashItem } from './trash';

const { locations, sentPlans, scheduleAssignments, scheduleDays, scheduleItems, vehicles } = schema;

// ---- Tage -------------------------------------------------------------------

function normalizeDate(date: unknown): string | null {
	return typeof date === 'string' && /^\d{4}-\d{2}-\d{2}$/.test(date) ? date : null;
}

function requireLabel(label: unknown): string {
	const l = typeof label === 'string' ? label.trim() : '';
	if (!l) error(400, 'Tagesname fehlt.');
	return l;
}

// Datierte Tage chronologisch, undatierte danach in Anlage-Reihenfolge.
export async function listDays(eventId: number, q: Executor = db): Promise<ScheduleDay[]> {
	return q
		.select({
			id: scheduleDays.id,
			eventId: scheduleDays.eventId,
			label: scheduleDays.label,
			date: scheduleDays.date,
			sortOrder: scheduleDays.sortOrder,
			planning: scheduleDays.planning
		})
		.from(scheduleDays)
		.where(eq(scheduleDays.eventId, eventId))
		.orderBy(
			sql`${scheduleDays.date} asc nulls last`,
			asc(scheduleDays.sortOrder),
			asc(scheduleDays.id)
		);
}

export async function getDay(id: number): Promise<ScheduleDay> {
	const [day] = await db.select().from(scheduleDays).where(eq(scheduleDays.id, id));
	if (!day) error(404, 'Tag nicht gefunden.');
	return day;
}

export async function assignmentCounts(eventId: number): Promise<Record<number, number>> {
	const rows = await db
		.select({ personId: scheduleAssignments.personId, n: sql<number>`count(*)::int` })
		.from(scheduleAssignments)
		.innerJoin(scheduleItems, eq(scheduleItems.id, scheduleAssignments.itemId))
		.innerJoin(scheduleDays, eq(scheduleDays.id, scheduleItems.dayId))
		.where(eq(scheduleDays.eventId, eventId))
		.groupBy(scheduleAssignments.personId);
	return Object.fromEntries(rows.map((r) => [r.personId, r.n]));
}

// Aufgaben der Veranstaltung in Tag- und Zeit-Reihenfolge, mit den Eingeteilten (#lib/chores)
export async function listChores(eventId: number): Promise<Chore[]> {
	const rows = await db
		.select({
			id: scheduleItems.id,
			title: scheduleItems.title,
			dayId: scheduleDays.id,
			day: scheduleDays.label,
			date: scheduleDays.date,
			time: scheduleItems.time,
			personIds: sql<
				number[]
			>`coalesce(array_agg(${scheduleAssignments.personId}) filter (where ${scheduleAssignments.personId} is not null), '{}')`
		})
		.from(scheduleItems)
		.innerJoin(scheduleDays, eq(scheduleDays.id, scheduleItems.dayId))
		.leftJoin(scheduleAssignments, eq(scheduleAssignments.itemId, scheduleItems.id))
		.where(and(eq(scheduleItems.eventId, eventId), eq(scheduleItems.chore, true)))
		.groupBy(scheduleItems.id, scheduleDays.id)
		.orderBy(scheduleDays.date, scheduleDays.sortOrder, scheduleItems.time, scheduleItems.id);
	return rows.map((r) => ({ ...r, time: hhmm(r.time) }));
}

export async function createDay(
	eventId: number,
	label: unknown,
	date: unknown,
	q: Executor = db,
	planning = false
): Promise<ScheduleDay> {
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

// date weggelassen: bleibt
export async function updateDay(id: number, label: unknown, date: unknown): Promise<void> {
	await db
		.update(scheduleDays)
		.set({
			label: requireLabel(label),
			...(date !== undefined && { date: normalizeDate(date) })
		})
		.where(eq(scheduleDays.id, id));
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
	if (!m || Number(m[1]) > 23 || Number(m[2]) > 59) error(400, `Ungültige Uhrzeit: ${s}.`);
	return `${m[1].padStart(2, '0')}:${m[2]}`;
}

const hhmm = (t: string | null) => (t ? t.slice(0, 5) : null);
const note = (value: unknown) => (typeof value === 'string' && value.trim() ? value.trim() : null);

// ---- Programmpunkte + Zuordnungen -------------------------------------------

export async function listItems(dayIds: number[], q: Executor = db): Promise<ScheduleItem[]> {
	if (dayIds.length === 0) return [];
	const rows = await q
		.select({ item: scheduleItems, location: locations, vehicle: vehicles })
		.from(scheduleItems)
		.leftJoin(locations, eq(locations.id, scheduleItems.locationId))
		.leftJoin(vehicles, eq(vehicles.id, scheduleItems.vehicleId))
		.where(inArray(scheduleItems.dayId, dayIds))
		// Nach Uhrzeit, ohne Uhrzeit zuletzt; nur nach sortOrder stünde Nachgetragenes immer am Ende
		.orderBy(asc(scheduleItems.time), asc(scheduleItems.sortOrder), asc(scheduleItems.id));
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
	return rows.map(({ item, location, vehicle }) => ({
		id: item.id,
		dayId: item.dayId,
		time: hhmm(item.time),
		endTime: hhmm(item.endTime),
		timeNote: item.timeNote,
		title: item.title,
		locationId: item.locationId,
		location: location && {
			...location,
			...(locationCoords(location.id, index) ?? {}),
			address: locationAddress(location.id, index)
		},
		fromLocationId: item.fromLocationId,
		shuttleDetail: item.shuttleDetail,
		vehicleId: item.vehicleId,
		splitId: item.splitId,
		vehicle,
		locationLabel: itemLocationLabel(item, index),
		teamInfo: item.teamInfo,
		info: item.info,
		chore: item.chore,
		needed: item.needed,
		sortOrder: item.sortOrder,
		personIds: assignments.filter((a) => a.itemId === item.id).map((a) => a.personId),
		driverIds: assignments.filter((a) => a.itemId === item.id && a.driver).map((a) => a.personId),
		responsibleIds: isShuttle(item)
			? []
			: assignments.filter((a) => a.itemId === item.id && a.responsible).map((a) => a.personId),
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
	vehicleId?: number | null;
	teamInfo?: unknown;
	info?: unknown;
	chore?: unknown;
	needed?: unknown;
}

function neededCount(value: unknown): number | null {
	if (value == null) return null;
	const n = Number(value);
	if (!Number.isInteger(n) || n < 1 || n > 999)
		error(400, 'Benötigte Personen: bitte eine Zahl von 1 bis 999.');
	return n;
}

function itemValues(input: ItemInput) {
	const title = typeof input.title === 'string' ? input.title.trim() : '';
	if (!title) error(400, 'Titel fehlt.');
	const fromLocationId = input.fromLocationId || null;
	if (fromLocationId != null && !input.locationId)
		error(400, 'Ein Shuttle braucht ein Ziel (Ort).');
	if (fromLocationId != null && fromLocationId === input.locationId)
		error(400, 'Start und Ziel der Fahrt sind gleich.');
	const shuttleDetail = (input.shuttleDetail ?? DEFAULT_SHUTTLE_DETAIL) as ShuttleDetail;
	if (!SHUTTLE_DETAILS.some((d) => d.id === shuttleDetail))
		error(400, 'Ungültige Auswahl bei „Namen in der Slack-Nachricht“.');
	return {
		time: parseTime(input.time),
		endTime: parseTime(input.endTime),
		timeNote: note(input.timeNote),
		title,
		locationId: input.locationId || null,
		fromLocationId,
		shuttleDetail,
		vehicleId: fromLocationId == null ? null : input.vehicleId || null,
		teamInfo: Boolean(input.teamInfo),
		info: fromLocationId == null && Boolean(input.info),
		// Shuttle, Hinweis und Aufgabe schließen sich aus
		chore: fromLocationId == null && !input.info && Boolean(input.chore),
		needed: fromLocationId == null && !input.info ? neededCount(input.needed) : null
	};
}

export async function createItem(
	day: Pick<ScheduleDay, 'id' | 'eventId'>,
	input: ItemInput,
	q: Executor = db,
	sortOrder?: number
): Promise<number> {
	const [row] = await q
		.insert(scheduleItems)
		.values({
			...itemValues(input),
			dayId: day.id,
			eventId: day.eventId,
			sortOrder:
				sortOrder ??
				sql`(select coalesce(max(${scheduleItems.sortOrder}), -1) + 1 from ${scheduleItems} where ${scheduleItems.dayId} = ${day.id})`
		})
		.returning({ id: scheduleItems.id });
	return row.id;
}

export type ItemPeople = { id: number; driver?: boolean | null; responsible?: boolean | null }[];

// Genau diese Personen einteilen. Wer schon dabei ist, behält den Status („nicht mitgefahren“ usw.).
async function setItemPeople(itemId: number, persons: ItemPeople, tx: Executor): Promise<void> {
	await tx.delete(scheduleAssignments).where(
		and(
			eq(scheduleAssignments.itemId, itemId),
			notInArray(
				scheduleAssignments.personId,
				persons.map((p) => p.id)
			)
		)
	);
	for (const p of persons)
		await setAssignment(
			itemId,
			p.id,
			true,
			{ driver: Boolean(p.driver), responsible: Boolean(p.responsible) },
			tx
		);
}

export async function touchItem(id: number, by: string | null, q: Executor = db): Promise<void> {
	await q
		.update(scheduleItems)
		.set({ updatedAt: sql`now()`, updatedBy: by })
		.where(eq(scheduleItems.id, id));
}

// Wiederkehrende Programmpunkte: derselbe Punkt wird 1:1 auf mehreren Tagen angelegt, statt ein
// eigenes Wiederholungsregel-Modell einzuführen.
export async function createItemOnDays(
	days: Pick<ScheduleDay, 'id' | 'eventId'>[],
	input: ItemInput,
	persons: ItemPeople,
	by: string | null
): Promise<number[]> {
	return db.transaction(async (tx) => {
		const ids: number[] = [];
		for (const day of days) {
			const id = await createItem(day, input, tx);
			await setItemPeople(id, persons, tx);
			await touchItem(id, by, tx);
			await record(tx, { kind: 'item', entityId: id, text: 'Angelegt', by, eventId: day.eventId });
			ids.push(id);
		}
		return ids;
	});
}

// dayId: Punkt auf einen anderen Tag derselben Veranstaltung verschieben.
// base: der Stand, den die bearbeitende Person vor sich hatte. Passt er nicht mehr, wird nichts
// gespeichert und der aktuelle Stand zurückgegeben. persons weggelassen: Einteilung bleibt.
export async function updateItem(
	id: number,
	dayId: number,
	input: ItemInput,
	opts: { by: string | null; persons?: ItemPeople | null; base?: ItemState | null }
): Promise<ItemConflict | null> {
	const values = itemValues(input);
	return db.transaction(async (tx) => {
		const [row] = await tx
			.select()
			.from(scheduleItems)
			.where(eq(scheduleItems.id, id))
			.for('update');
		if (!row) error(404, 'Programmpunkt nicht gefunden.');
		if (opts.base) {
			const assigned = await tx
				.select({
					id: scheduleAssignments.personId,
					driver: scheduleAssignments.driver,
					responsible: scheduleAssignments.responsible
				})
				.from(scheduleAssignments)
				.where(eq(scheduleAssignments.itemId, id));
			const {
				dayId,
				timeNote,
				title,
				locationId,
				fromLocationId,
				shuttleDetail,
				vehicleId,
				teamInfo,
				info,
				chore,
				needed
			} = row;
			const current: ItemState = {
				dayId,
				time: hhmm(row.time),
				endTime: hhmm(row.endTime),
				timeNote,
				title,
				locationId,
				fromLocationId,
				shuttleDetail,
				vehicleId,
				teamInfo,
				info,
				chore,
				needed,
				people: assigned
			};
			if (!sameState(opts.base, current)) {
				const name = row.updatedBy
					? (await listPeople(row.eventId)).find((p) => p.email === row.updatedBy)?.name
					: null;
				return { current, by: name ?? row.updatedBy, at: row.updatedAt };
			}
		}
		const before = (await itemSnapshot(id, tx))!;
		// Die gemeldete Verspätung galt der alten Uhrzeit.
		const sameTime =
			hhmm(row.time) === values.time && hhmm(row.endTime) === values.endTime && row.dayId === dayId;
		await tx
			.update(scheduleItems)
			.set({ ...values, dayId, ...(sameTime ? {} : { delayMinutes: 0 }) })
			.where(eq(scheduleItems.id, id));
		if (opts.persons) await setItemPeople(id, opts.persons, tx);
		await touchItem(id, opts.by, tx);
		await record(tx, {
			kind: 'item',
			entityId: id,
			text: await describeItem(before, (await itemSnapshot(id, tx))!, tx),
			by: opts.by,
			eventId: row.eventId,
			before
		});
		return null;
	});
}

// Nummern einer Aufteilung neu vergeben (nach Uhrzeit); bleibt eine Fahrt übrig, ist sie wieder normal.
export async function renumberSplit(splitId: number, q: Executor = db): Promise<void> {
	const rows = await q
		.select({ id: scheduleItems.id, title: scheduleItems.title })
		.from(scheduleItems)
		.where(eq(scheduleItems.splitId, splitId))
		.orderBy(sql`${scheduleItems.time} nulls last`, asc(scheduleItems.id));
	for (const [n, r] of rows.entries())
		await q
			.update(scheduleItems)
			.set({
				title: splitTitle(r.title, n + 1, rows.length),
				...(rows.length === 1 && { splitId: null })
			})
			.where(eq(scheduleItems.id, r.id));
}

// wholeSplit: bei einer aufgeteilten Fahrt alle Teilfahrten löschen; sonst die übrigen neu nummerieren
export async function deleteItem(
	id: number,
	wholeSplit = false,
	by: string | null = null
): Promise<void> {
	await db.transaction(async (tx) => {
		const [part] = await tx
			.select({ splitId: scheduleItems.splitId })
			.from(scheduleItems)
			.where(eq(scheduleItems.id, id));
		const ids =
			wholeSplit && part?.splitId != null
				? (
						await tx
							.select({ id: scheduleItems.id })
							.from(scheduleItems)
							.where(eq(scheduleItems.splitId, part.splitId))
					).map((r) => r.id)
				: [id];
		for (const i of ids) await trashItem(i, by, tx);
		const [row] = await tx
			.delete(scheduleItems)
			.where(eq(scheduleItems.id, id))
			.returning({ splitId: scheduleItems.splitId });
		if (row?.splitId == null) return;
		if (wholeSplit) await tx.delete(scheduleItems).where(eq(scheduleItems.splitId, row.splitId));
		else await renumberSplit(row.splitId, tx);
	});
}

// Weggelassene Markierung bleibt, wie sie ist (bzw. neu: keine).
export async function setAssignment(
	itemId: number,
	personId: number,
	assigned: boolean,
	flags: { driver?: boolean | null; responsible?: boolean | null } = {},
	q: Executor = db
): Promise<void> {
	const set = Object.fromEntries(Object.entries(flags).filter(([, v]) => v != null));
	if (assigned && Object.keys(set).length)
		await q
			.insert(scheduleAssignments)
			.values({ itemId, personId, ...set })
			.onConflictDoUpdate({
				target: [scheduleAssignments.itemId, scheduleAssignments.personId],
				set
			});
	else if (assigned)
		await q.insert(scheduleAssignments).values({ itemId, personId }).onConflictDoNothing();
	else
		await q
			.delete(scheduleAssignments)
			.where(
				and(eq(scheduleAssignments.itemId, itemId), eq(scheduleAssignments.personId, personId))
			);
}

// ---- Nachrichten aus dem Zeitplan bauen -------------------------------------

// Titel im gemerkten Stand (planRows). Nicht ändern: „Nur Änderungen“ vergleicht diesen Text, sonst
// gälte der Plan aller als geändert.
const shownTitle = (i: ScheduleItem) => (i.info ? `ℹ️ ${i.title}` : i.title);
// In der Nachricht steht das Symbol vorn und zeigt die Art
const kindIcon = (i: ScheduleItem) =>
	isShuttle(i) ? vehicleEmoji(i.vehicle) : i.info ? 'ℹ️' : '🕐';

// Ein Block je Punkt, wie Slack ihn lesbar zeigt (keine Tabelle: Tabs werden dort keine Spalten):
// Symbol, Zeit fett, Titel; darunter nur, was es gibt - Ort, ob man fährt, wer verantwortlich ist und
// bei Team-Info wer noch dabei ist. Eine Leerzeile trennt die Punkte.
// Darüber eine Zeile Überblick: erster Termin und Fahrten am Steuer.
function formatMessageBody(items: ScheduleItem[], people: Person[], personId: number): string {
	const peopleById = new Map(people.map((p) => [p.id, p.name]));
	const blocks = items.map((item) => {
		const extra = isShuttle(item)
			? shuttleDetailText(item, personId, item.shuttleDetail, (id) => peopleById.get(id))
			: '';
		const title = extra ? `${item.title || 'Shuttle'} (${extra})` : item.title;
		const time = timeLabel(item);
		const team = item.teamInfo
			? item.personIds
					.filter((id) => id !== personId)
					.map((id) => peopleById.get(id))
					.filter(Boolean)
					.join(', ')
			: '';
		const lead = responsibleNames(item, peopleById);
		return [
			[kindIcon(item), time && `*${time}*`, title].filter(Boolean).join('  '),
			item.locationLabel && `      📍 ${item.locationLabel}`,
			isShuttle(item) && item.driverIds.includes(personId) && '      🔑 Du fährst',
			lead && `      👑 Verantwortlich: ${lead}`,
			team && `      👥 ${team}`
		]
			.filter(Boolean)
			.join('\n');
	});
	const first = items.find((i) => i.time && !i.info);
	const driving = items.filter((i) => isShuttle(i) && i.driverIds.includes(personId)).length;
	const leading = items.filter((i) => i.responsibleIds.includes(personId)).length;
	const summary = [
		first && `Erster Programmpunkt ${first.time}`,
		driving && `du fährst ${driving === 1 ? 'eine Fahrt' : `${driving} Fahrten`}`,
		leading && `${leading}× verantwortlich`
	]
		.filter(Boolean)
		.join(' · ');
	return [summary, ...blocks].filter(Boolean).join('\n\n');
}

// Alle Verantwortlichen, auch man selbst: so weiß jede*r, wen sie fragen kann.
const responsibleNames = (item: ScheduleItem, nameOf: Map<number, string>) =>
	item.responsibleIds
		.map((id) => nameOf.get(id) ?? '')
		.filter(Boolean)
		.sort((a, b) => a.localeCompare(b, 'de'))
		.join(', ');

function formatDateDE(iso: string): string {
	const [y, m, d] = iso.split('-');
	return `${d}.${m}.${y}`;
}

const planRows = (
	items: ScheduleItem[],
	personId: number,
	nameOf: Map<number, string>
): PlanRow[] =>
	items.map((i) => ({
		id: i.id,
		time: timeLabel(i),
		title: shownTitle(i),
		location: i.locationLabel ?? '',
		// Nur, wenn die Nachricht die Fahrer*innen nennt
		drivers:
			isShuttle(i) &&
			shuttleDetailText(i, personId, i.shuttleDetail, () => 'x').startsWith('Fahrer*')
				? i.driverIds
						.map((id) => nameOf.get(id) ?? '')
						.filter(Boolean)
						.sort((a, b) => a.localeCompare(b, 'de'))
						.join(', ')
				: '',
		responsible: responsibleNames(i, nameOf)
	}));

// Nach erfolgreichem Versand: was die Person jetzt kennt.
export async function rememberSentPlan(
	personId: number,
	dayId: number,
	test: boolean,
	plan: string
): Promise<void> {
	const rows = parsePlan(plan);
	if (!rows) return;
	await db
		.insert(sentPlans)
		.values({ personId, dayId, test, rows })
		.onConflictDoUpdate({
			target: [sentPlans.personId, sentPlans.dayId, sentPlans.test],
			set: { rows, sentAt: sql`now()` }
		});
}

// Kopf der Plan-Nachricht in der Stimme von Agenda (dem Pinguin, Absender aller Pläne). Nur der Kopf
// spricht, der Plan darunter bleibt sachlich. Vorname = erstes Wort des Namens.
export function agendaHead(
	name: string,
	day: { label: string; date: string | null },
	changed: boolean
): string {
	const first = name.trim().split(/\s+/)[0];
	const when = `${day.label}${day.date ? ` (${formatDateDE(day.date)})` : ''}`;
	return changed
		? `Hallo ${first}, hier ist Agenda 🐧 An deinem Plan für ${when} hat sich etwas geändert:`
		: `Hallo ${first}, hier ist Agenda 🐧 Das steht für dich an – ${when}:`;
}

// changesSince: nur Personen, deren Plan sich seit dem letzten (Test- bzw. echten) Versand geändert hat.
export async function buildMessagesForDay(
	dayId: number,
	slack: { workspace: string; users: SlackUser[]; byEmail: Map<string, string> },
	changesSince?: 'test' | 'live'
): Promise<MessageEntry[]> {
	const day = await getDay(dayId);
	const [items, people] = await Promise.all([listItems([dayId]), listPeople(day.eventId)]);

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
		const saved = person.slackWorkspace === slack.workspace ? person.slackId : null;
		const match = slackMatch(person, slack.users, slack.byEmail, saved);
		return {
			personId: person.id,
			kind: !sent ? 'plan' : before ? 'changes' : 'new',
			plan: JSON.stringify(plan),
			personName: person.name,
			slackId: match.user?.id ?? null,
			nameSlack: match.user?.label ?? null,
			matchedBy: match.by,
			matchScore: match.score,
			matchQuality: match.quality,
			nItems: relevantItems.length,
			// Unsichere Treffer erst nach Prüfung: sonst geht der Plan womöglich an jemand anderen.
			include: !!match.user && match.quality === 'good',
			messageHead: agendaHead(person.name, day, !!before),
			messageBody: before
				? changes
				: formatMessageBody(relevantItems, people, person.id) ||
					'An diesem Tag bist du nirgends eingeteilt.'
		} satisfies MessageEntry;
	});
}

// Je Tag (außer im Planungsmodus): wie viele Personen seit dem letzten echten Versand einen anderen
// Plan haben. Wer noch nie etwas bekommen hat, zählt nicht: das ist kein veralteter Plan.
export async function outdatedPlans(eventId: number): Promise<{ dayId: number; count: number }[]> {
	const days = (await listDays(eventId)).filter((d) => !d.planning);
	if (!days.length) return [];
	const [items, people, sent] = await Promise.all([
		listItems(days.map((d) => d.id)),
		listPeople(eventId),
		db
			.select()
			.from(sentPlans)
			.where(
				and(
					inArray(
						sentPlans.dayId,
						days.map((d) => d.id)
					),
					eq(sentPlans.test, false)
				)
			)
	]);
	const nameOf = new Map(people.map((p) => [p.id, p.name]));
	return days
		.map((day) => {
			const dayItems = items.filter((i) => i.dayId === day.id);
			const count = sent.filter(
				(s) =>
					s.dayId === day.id &&
					nameOf.has(s.personId) &&
					planChanges(
						s.rows,
						planRows(
							dayItems.filter((i) => i.personIds.includes(s.personId)),
							s.personId,
							nameOf
						)
					) !== ''
			).length;
			return { dayId: day.id, count };
		})
		.filter((d) => d.count > 0);
}

// ---- „Mein Plan“ --------------------------------------------------------------

export interface PersonalScheduleDay {
	day: ScheduleDay;
	items: ScheduleItem[];
}

export async function getPersonalSchedule(
	personId: number,
	eventId: number
): Promise<PersonalScheduleDay[]> {
	const days = (await listDays(eventId)).filter((d) => !d.planning);
	const [all, people] = await Promise.all([listItems(days.map((d) => d.id)), listPeople(eventId)]);
	// Namen nur bei Team-Info, wie in der Slack-Nachricht, und wer das eigene Shuttle fährt - sonst bleibt es bei den IDs.
	const names = (ids: number[]) => people.filter((p) => ids.includes(p.id)).map((p) => p.name);
	const items = all
		.filter((i) => i.personIds.includes(personId))
		.map((i) => ({
			...i,
			...(i.teamInfo && {
				team: names(i.personIds.filter((id) => id !== personId && !i.missedIds.includes(id)))
			}),
			...(isShuttle(i) && {
				drivers: names(i.driverIds.filter((id) => !i.missedIds.includes(id)))
			}),
			...(i.responsibleIds.length > 0 && { responsible: names(i.responsibleIds) })
		}));
	return days
		.map((day) => ({ day, items: items.filter((i) => i.dayId === day.id) }))
		.filter((d) => d.items.length > 0);
}
