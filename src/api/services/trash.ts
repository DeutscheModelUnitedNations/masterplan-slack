// Papierkorb und Verlauf für Programmpunkte, Personen, Orte und Gruppen.
// Gelöscht wird wie bisher; vorher kommt ein Abzug samt Verknüpfungen in `trash`. Wiederherstellen legt
// alles mit den alten ids wieder an; Verknüpfungen zu inzwischen Gelöschtem fallen weg.
// ponytail: Tage und ganze Veranstaltungen landen nicht im Papierkorb, ebenso wenig, was ein Import ersetzt.
import { error } from '@sveltejs/kit';
import { and, desc, eq, inArray, isNotNull, isNull, lt, ne, sql } from 'drizzle-orm';
import type { PgTable } from 'drizzle-orm/pg-core';
import { db, schema, type Executor } from '#api/db/db.ts';
import type { TrashKind } from '#api/db/schema.ts';

const {
	drinks,
	drinkStrokes,
	events,
	groupMembers,
	groups,
	history,
	locations,
	people,
	personDayStarts,
	scheduleAssignments,
	scheduleDays,
	scheduleItems,
	trash,
	vehicles
} = schema;

export const KEEP_DAYS = 30;

export const TRASH_PERMISSION = {
	item: 'schedule.edit',
	person: 'people.edit',
	location: 'locations.edit',
	group: 'groups.edit'
} as const;
export const READ_PERMISSION = {
	item: 'schedule.read',
	person: 'people.read',
	location: 'locations.read',
	group: 'groups.read'
} as const;

const editionOf = async (eventId: number, q: Executor) =>
	(await q.select({ id: events.editionId }).from(events).where(eq(events.id, eventId)))[0].id;

// ---- Verlauf ----------------------------------------------------------------

export async function record(
	q: Executor,
	entry: {
		kind: TrashKind;
		entityId: number;
		text: string;
		by: string | null;
		eventId: number | null;
		editionId?: number;
		before?: unknown;
	}
): Promise<void> {
	if (!entry.text) return;
	await q.insert(history).values({
		...entry,
		editionId: entry.editionId ?? (await editionOf(entry.eventId!, q))
	});
}

export async function listHistory(kind: TrashKind, entityId: number) {
	return db
		.select({
			id: history.id,
			text: history.text,
			by: history.by,
			at: history.at,
			canRevert: sql<boolean>`${history.before} is not null`
		})
		.from(history)
		.where(and(eq(history.kind, kind), eq(history.entityId, entityId)))
		.orderBy(desc(history.at), desc(history.id))
		.limit(50);
}

// „Uhrzeit: 08:00 → 08:30“ für jedes geänderte Feld; leer, wenn sich nichts geändert hat.
export function describe(
	before: Record<string, unknown>,
	after: Record<string, unknown>,
	labels: Record<string, string>,
	show: (key: string, value: unknown) => string = (_k, v) => (v == null || v === '' ? '–' : `${v}`)
): string {
	return Object.entries(labels)
		.filter(([key]) => key in after && JSON.stringify(before[key]) !== JSON.stringify(after[key]))
		.map(([key, label]) => `${label}: ${show(key, before[key])} → ${show(key, after[key])}`)
		.join('; ');
}

// „Personen: + Alma Ahorn, − Bruno Birke“
export function describeMembers(
	label: string,
	before: number[],
	after: number[],
	name: (id: number) => string
): string {
	const added = after.filter((id) => !before.includes(id)).map((id) => `+ ${name(id)}`);
	const removed = before.filter((id) => !after.includes(id)).map((id) => `− ${name(id)}`);
	return added.length || removed.length ? `${label}: ${[...added, ...removed].join(', ')}` : '';
}

export const joinChanges = (...parts: string[]) => parts.filter(Boolean).join('; ');

// ---- Programmpunkte: Abzug und Beschreibung ----------------------------------

type ItemRow = typeof scheduleItems.$inferSelect;
type AssignmentRow = typeof scheduleAssignments.$inferSelect;

export async function itemSnapshot(id: number, q: Executor) {
	const [item] = await q.select().from(scheduleItems).where(eq(scheduleItems.id, id));
	if (!item) return null;
	const assignments = await q
		.select()
		.from(scheduleAssignments)
		.where(eq(scheduleAssignments.itemId, id));
	return { item, assignments };
}

const hhmm = (t: string | null) => t?.slice(0, 5) ?? null;

export async function describeItem(
	before: { item: ItemRow; assignments: AssignmentRow[] },
	after: { item: ItemRow; assignments: AssignmentRow[] },
	q: Executor
): Promise<string> {
	const [locs, days, cars, persons] = await Promise.all([
		q.select({ id: locations.id, name: locations.name }).from(locations),
		q
			.select({ id: scheduleDays.id, label: scheduleDays.label })
			.from(scheduleDays)
			.where(eq(scheduleDays.eventId, after.item.eventId)),
		q
			.select({ id: vehicles.id, name: vehicles.name })
			.from(vehicles)
			.where(eq(vehicles.eventId, after.item.eventId)),
		q
			.select({ id: people.id, name: people.name })
			.from(people)
			.where(
				inArray(people.id, [
					...new Set([...before.assignments, ...after.assignments].map((a) => a.personId))
				])
			)
	]);
	const nameIn = (rows: { id: number; name?: string; label?: string }[], id: unknown) =>
		id == null
			? '–'
			: (rows.find((r) => r.id === id)?.name ?? rows.find((r) => r.id === id)?.label ?? '?');
	const flat = (s: { item: ItemRow }) => ({
		...s.item,
		time: [hhmm(s.item.time), hhmm(s.item.endTime)].filter(Boolean).join('–') || null,
		info: s.item.info ? 'Hinweis' : s.item.chore ? 'Aufgabe' : 'Termin',
		teamInfo: s.item.teamInfo ? 'an' : 'aus'
	});
	const fields = describe(
		flat(before),
		flat(after),
		{
			title: 'Titel',
			dayId: 'Tag',
			time: 'Uhrzeit',
			timeNote: 'Zeit-Hinweis',
			fromLocationId: 'Start',
			locationId:
				before.item.fromLocationId != null || after.item.fromLocationId != null ? 'Ziel' : 'Ort',
			vehicleId: 'Fahrzeug',
			info: 'Art',
			teamInfo: 'Team-Info',
			needed: 'Benötigte Personen'
		},
		(key, value) =>
			key === 'locationId' || key === 'fromLocationId'
				? nameIn(locs, value)
				: key === 'dayId'
					? nameIn(days, value)
					: key === 'vehicleId'
						? nameIn(cars, value)
						: value == null || value === ''
							? '–'
							: `${value}`
	);
	const name = (id: number) => nameIn(persons, id);
	const ids = (s: { assignments: AssignmentRow[] }, driver: boolean) =>
		s.assignments.filter((a) => a.driver === driver).map((a) => a.personId);
	const lead = (s: { assignments: AssignmentRow[] }) =>
		s.assignments.filter((a) => a.responsible).map((a) => a.personId);
	return joinChanges(
		fields,
		describeMembers('Personen', ids(before, false), ids(after, false), name),
		describeMembers('Fahrer*innen', ids(before, true), ids(after, true), name),
		describeMembers('Verantwortlich', lead(before), lead(after), name)
	);
}

// Zeile im Verlauf für eine Änderung an einem Programmpunkt; `before` ist der Abzug von vorher.
export async function recordItem(
	id: number,
	before: Awaited<ReturnType<typeof itemSnapshot>>,
	by: string | null,
	q: Executor
): Promise<void> {
	const after = await itemSnapshot(id, q);
	if (!after) return;
	await record(q, {
		kind: 'item',
		entityId: id,
		text: before ? await describeItem(before, after, q) : 'Angelegt',
		by,
		eventId: after.item.eventId,
		...(before && { before })
	});
}

// ---- In den Papierkorb ------------------------------------------------------

// Auch täglich (hooks.server.ts), falls lange niemand etwas löscht
export async function purge(q: Executor = db): Promise<void> {
	await q
		.delete(trash)
		.where(lt(trash.deletedAt, sql`now() - make_interval(days => ${KEEP_DAYS})`));
}

async function put(
	q: Executor,
	entry: {
		kind: TrashKind;
		entityId: number;
		label: string;
		data: Record<string, unknown>;
		by: string | null;
		eventId: number | null;
		editionId: number;
	}
): Promise<void> {
	await purge(q);
	const { by, ...rest } = entry;
	await q.insert(trash).values({ ...rest, deletedBy: by });
	await record(q, { ...entry, text: 'Gelöscht' });
}

export async function trashItem(id: number, by: string | null, q: Executor): Promise<void> {
	const snap = await itemSnapshot(id, q);
	if (!snap) return;
	const [day] = await q.select().from(scheduleDays).where(eq(scheduleDays.id, snap.item.dayId));
	const siblings =
		snap.item.splitId == null
			? []
			: (
					await q
						.select({ id: scheduleItems.id })
						.from(scheduleItems)
						.where(and(eq(scheduleItems.splitId, snap.item.splitId), ne(scheduleItems.id, id)))
				).map((r) => r.id);
	await put(q, {
		kind: 'item',
		entityId: id,
		label: `${snap.item.title}${day ? ` (${day.label})` : ''}`,
		// siblings: Bleibt nur eine Teilfahrt übrig, verliert sie ihre splitId; beim Wiederherstellen kommt sie zurück.
		data: { ...snap, siblings },
		by,
		eventId: snap.item.eventId,
		editionId: await editionOf(snap.item.eventId, q)
	});
}

export async function trashPerson(id: number, by: string | null, q: Executor): Promise<void> {
	const [person] = await q.select().from(people).where(eq(people.id, id));
	if (!person) return;
	const [assignments, memberships, dayStarts, strokes] = await Promise.all([
		q.select().from(scheduleAssignments).where(eq(scheduleAssignments.personId, id)),
		q.select().from(groupMembers).where(eq(groupMembers.personId, id)),
		q.select().from(personDayStarts).where(eq(personDayStarts.personId, id)),
		q.select().from(drinkStrokes).where(eq(drinkStrokes.personId, id))
	]);
	await put(q, {
		kind: 'person',
		entityId: id,
		label: person.name,
		data: { person, assignments, memberships, dayStarts, strokes },
		by,
		eventId: null,
		editionId: person.editionId
	});
}

export async function trashLocation(id: number, by: string | null, q: Executor): Promise<void> {
	const [location] = await q.select().from(locations).where(eq(locations.id, id));
	if (!location) return;
	const [children, asTarget, asStart, dayStarts] = await Promise.all([
		q.select({ id: locations.id }).from(locations).where(eq(locations.parentId, id)),
		q.select({ id: scheduleItems.id }).from(scheduleItems).where(eq(scheduleItems.locationId, id)),
		q
			.select({ id: scheduleItems.id })
			.from(scheduleItems)
			.where(eq(scheduleItems.fromLocationId, id)),
		q.select().from(personDayStarts).where(eq(personDayStarts.locationId, id))
	]);
	await put(q, {
		kind: 'location',
		entityId: id,
		label: location.name,
		data: {
			location,
			children: children.map((r) => r.id),
			asTarget: asTarget.map((r) => r.id),
			asStart: asStart.map((r) => r.id),
			dayStarts
		},
		by,
		eventId: location.eventId,
		editionId: await editionOf(location.eventId, q)
	});
}

export async function trashGroup(id: number, by: string | null, q: Executor): Promise<void> {
	const [group] = await q.select().from(groups).where(eq(groups.id, id));
	if (!group) return;
	const members = await q.select().from(groupMembers).where(eq(groupMembers.groupId, id));
	await put(q, {
		kind: 'group',
		entityId: id,
		label: group.name,
		data: { group, members: members.map((m) => m.personId) },
		by,
		eventId: group.eventId,
		editionId: await editionOf(group.eventId, q)
	});
}

// ---- Auflisten und wiederherstellen -----------------------------------------

export async function listTrash(editionId: number) {
	return db
		.select({
			id: trash.id,
			kind: trash.kind,
			label: trash.label,
			eventId: trash.eventId,
			deletedBy: trash.deletedBy,
			deletedAt: trash.deletedAt
		})
		.from(trash)
		.where(
			and(
				eq(trash.editionId, editionId),
				sql`${trash.deletedAt} >= now() - make_interval(days => ${KEEP_DAYS})`
			)
		)
		.orderBy(desc(trash.deletedAt));
}

export async function getTrash(id: number) {
	const [row] = await db.select().from(trash).where(eq(trash.id, id));
	if (!row) error(404, 'Nicht mehr im Papierkorb.');
	return row;
}

const existing = async (
	q: Executor,
	table:
		| typeof people
		| typeof drinks
		| typeof scheduleItems
		| typeof groups
		| typeof locations
		| typeof scheduleDays,
	ids: number[]
) =>
	ids.length
		? new Set(
				(await q.select({ id: table.id }).from(table).where(inArray(table.id, ids))).map(
					(r) => r.id
				)
			)
		: new Set<number>();

// Alte ids zurück: Verweise darauf (Verlauf, Links) passen wieder.
const insertWithId = (q: Executor, table: PgTable, row: object) =>
	q
		.insert(table)
		.overridingSystemValue()
		.values(row as never);

type AnyRow = Record<string, unknown> & { id: number };
const revive = <R extends AnyRow>(row: R): R => {
	// jsonb liefert Zeitstempel als Text zurück
	const out: AnyRow = { ...row };
	for (const k of ['departedAt', 'arrivedAt', 'updatedAt'])
		if (typeof out[k] === 'string') out[k] = new Date(out[k] as string);
	return out as R;
};

export async function restore(id: number, by: string | null): Promise<void> {
	const row = await getTrash(id);
	const d = row.data as Record<string, unknown>;
	try {
		await db.transaction(async (q) => {
			if (row.kind === 'item') {
				const item = revive(d.item as ItemRow & AnyRow);
				if (!(await existing(q, scheduleDays, [item.dayId])).size)
					error(400, 'Der Tag dieses Programmpunkts ist inzwischen gelöscht.');
				const locs = await existing(
					q,
					locations,
					[item.locationId, item.fromLocationId].filter((x): x is number => x != null)
				);
				const [car] = item.vehicleId
					? await q
							.select({ id: vehicles.id })
							.from(vehicles)
							.where(eq(vehicles.id, item.vehicleId))
					: [];
				await insertWithId(q, scheduleItems, {
					...item,
					locationId: item.locationId && locs.has(item.locationId) ? item.locationId : null,
					fromLocationId:
						item.fromLocationId && locs.has(item.fromLocationId) ? item.fromLocationId : null,
					vehicleId: car ? item.vehicleId : null
				});
				const assignments = d.assignments as AssignmentRow[];
				const alive = await existing(
					q,
					people,
					assignments.map((a) => a.personId)
				);
				const keep = assignments.filter((a) => alive.has(a.personId));
				if (keep.length) await insertWithId(q, scheduleAssignments, keep);
				if (item.splitId != null) {
					const siblings = (d.siblings ?? []) as number[];
					if (siblings.length)
						await q
							.update(scheduleItems)
							.set({ splitId: item.splitId })
							.where(
								and(
									inArray(scheduleItems.id, siblings),
									eq(scheduleItems.dayId, item.dayId),
									isNull(scheduleItems.splitId),
									isNotNull(scheduleItems.fromLocationId)
								)
							);
					const { renumberSplit } = await import('./schedule');
					await renumberSplit(item.splitId, q);
				}
			} else if (row.kind === 'person') {
				await insertWithId(q, people, d.person as object);
				const assignments = d.assignments as AssignmentRow[];
				const items = await existing(
					q,
					scheduleItems,
					assignments.map((a) => a.itemId)
				);
				const a = assignments.filter((x) => items.has(x.itemId));
				if (a.length) await insertWithId(q, scheduleAssignments, a);
				const memberships = d.memberships as { id: number; groupId: number }[];
				const gs = await existing(
					q,
					groups,
					memberships.map((m) => m.groupId)
				);
				const m = memberships.filter((x) => gs.has(x.groupId));
				if (m.length) await insertWithId(q, groupMembers, m);
				const starts = d.dayStarts as { dayId: number; locationId: number }[];
				const ds = await existing(
					q,
					scheduleDays,
					starts.map((s) => s.dayId)
				);
				const ls = await existing(
					q,
					locations,
					starts.map((s) => s.locationId)
				);
				const s = starts.filter((x) => ds.has(x.dayId) && ls.has(x.locationId));
				if (s.length) await insertWithId(q, personDayStarts, s);
				// Älteres im Papierkorb kennt noch keine Getränkeliste
				const strokes = (d.strokes ?? []) as {
					drinkId: number;
					byId: number | null;
					createdAt: string;
				}[];
				const dr = await existing(
					q,
					drinks,
					strokes.map((x) => x.drinkId)
				);
				const makers = await existing(
					q,
					people,
					strokes.flatMap((x) => x.byId ?? [])
				);
				const st = strokes
					.filter((x) => dr.has(x.drinkId))
					.map((x) => ({
						...x,
						byId: x.byId != null && makers.has(x.byId) ? x.byId : null,
						createdAt: new Date(x.createdAt)
					}));
				if (st.length) await insertWithId(q, drinkStrokes, st);
			} else if (row.kind === 'location') {
				const location = d.location as { id: number; parentId: number | null };
				const parent =
					location.parentId != null && (await existing(q, locations, [location.parentId])).size;
				await insertWithId(q, locations, {
					...location,
					parentId: parent ? location.parentId : null
				});
				const relink = async (
					ids: number[],
					set: object,
					column:
						| typeof locations.parentId
						| typeof scheduleItems.locationId
						| typeof scheduleItems.fromLocationId,
					table: typeof locations | typeof scheduleItems
				) => {
					if (ids.length)
						await q
							.update(table)
							.set(set)
							.where(and(inArray(table.id, ids), sql`${column} is null`));
				};
				// Liegt der Eltern-Ort inzwischen selbst in einem der früheren Unterorte, entstünde ein Kreis.
				const above = new Set<number>();
				for (let up = parent ? location.parentId : null; up != null && !above.has(up);) {
					above.add(up);
					const [next]: { parentId: number | null }[] = await q
						.select({ parentId: locations.parentId })
						.from(locations)
						.where(eq(locations.id, up));
					up = next?.parentId ?? null;
				}
				await relink(
					(d.children as number[]).filter((c) => !above.has(c)),
					{ parentId: location.id },
					locations.parentId,
					locations
				);
				await relink(
					d.asTarget as number[],
					{ locationId: location.id },
					scheduleItems.locationId,
					scheduleItems
				);
				await relink(
					d.asStart as number[],
					{ fromLocationId: location.id },
					scheduleItems.fromLocationId,
					scheduleItems
				);
				const starts = d.dayStarts as { personId: number; dayId: number }[];
				const ps = await existing(
					q,
					people,
					starts.map((s) => s.personId)
				);
				const ds = await existing(
					q,
					scheduleDays,
					starts.map((s) => s.dayId)
				);
				for (const s of starts.filter((x) => ps.has(x.personId) && ds.has(x.dayId)))
					await q
						.insert(personDayStarts)
						.overridingSystemValue()
						.values(s as never)
						.onConflictDoNothing();
			} else {
				await insertWithId(q, groups, d.group as object);
				const members = d.members as number[];
				const alive = [...(await existing(q, people, members))];
				if (alive.length)
					await q
						.insert(groupMembers)
						.values(alive.map((personId) => ({ groupId: row.entityId, personId })));
			}
			await q.delete(trash).where(eq(trash.id, id));
			await record(q, {
				kind: row.kind,
				entityId: row.entityId,
				text: 'Wiederhergestellt',
				by,
				eventId: row.eventId,
				editionId: row.editionId
			});
		});
	} catch (e) {
		const code =
			(e as { cause?: { code?: string }; code?: string }).cause?.code ??
			(e as { code?: string }).code;
		if (code === '23505')
			error(
				400,
				row.kind === 'person'
					? 'Es gibt inzwischen eine Person mit diesem Namen oder dieser E-Mail.'
					: 'Es gibt inzwischen einen Eintrag mit diesem Namen.'
			);
		throw e;
	}
}

// ---- Zurücksetzen -----------------------------------------------------------

// Programmpunkt auf den Stand vor einer Änderung im Verlauf zurück (samt allen späteren Änderungen).
// Nur der Plan: Live-Status (losgefahren, angekommen) bleibt. Was es nicht mehr gibt (Ort, Fahrzeug,
// Person, Tag), wird weggelassen. Das Zurücksetzen steht selbst im Verlauf und lässt sich so zurücknehmen.
export async function revertItem(historyId: number, by: string | null): Promise<number> {
	const [entry] = await db.select().from(history).where(eq(history.id, historyId));
	if (!entry || entry.kind !== 'item' || !entry.before)
		error(400, 'Zu dieser Änderung ist kein Stand gespeichert.');
	const saved = entry.before as { item: ItemRow; assignments: AssignmentRow[] };
	const { touchItem } = await import('./schedule');
	await db.transaction(async (tx) => {
		const current = await itemSnapshot(entry.entityId, tx);
		if (!current)
			error(
				404,
				'Den Programmpunkt gibt es nicht mehr – erst aus dem Papierkorb wiederherstellen.'
			);
		const s = saved.item;
		const place = async (id: number | null) =>
			id != null &&
			(await tx.select({ id: locations.id }).from(locations).where(eq(locations.id, id))).length >
				0;
		const car = async (id: number | null) =>
			id != null &&
			(await tx.select({ id: vehicles.id }).from(vehicles).where(eq(vehicles.id, id))).length > 0;
		const [day] = await tx
			.select({ id: scheduleDays.id })
			.from(scheduleDays)
			.where(and(eq(scheduleDays.id, s.dayId), eq(scheduleDays.eventId, current.item.eventId)));
		const dayId = day ? s.dayId : current.item.dayId;
		// Die gemeldete Verspätung galt der jetzigen Uhrzeit (wie beim Ändern).
		const sameTime =
			s.time === current.item.time &&
			s.endTime === current.item.endTime &&
			dayId === current.item.dayId;
		await tx
			.update(scheduleItems)
			.set({
				...(!sameTime && { delayMinutes: 0 }),
				dayId,
				time: s.time,
				endTime: s.endTime,
				timeNote: s.timeNote,
				title: s.title,
				locationId: (await place(s.locationId)) ? s.locationId : null,
				fromLocationId: (await place(s.fromLocationId)) ? s.fromLocationId : null,
				vehicleId: (await car(s.vehicleId)) ? s.vehicleId : null,
				shuttleDetail: s.shuttleDetail,
				teamInfo: s.teamInfo,
				info: s.info,
				// Verlauf von vor der Einführung kennt das Feld nicht
				chore: s.chore ?? false,
				needed: s.needed ?? null
			})
			.where(eq(scheduleItems.id, entry.entityId));
		const alive = new Set(
			(
				await tx
					.select({ id: people.id })
					.from(people)
					.where(inArray(people.id, [0, ...saved.assignments.map((a) => a.personId)]))
			).map((p) => p.id)
		);
		await tx.delete(scheduleAssignments).where(eq(scheduleAssignments.itemId, entry.entityId));
		// Inzwischen aufgeteilt: Wer in einer anderen Teilfahrt sitzt, käme sonst in zwei Fahrzeuge.
		const elsewhere = current.item.splitId
			? await tx
					.select({ personId: scheduleAssignments.personId })
					.from(scheduleAssignments)
					.innerJoin(scheduleItems, eq(scheduleItems.id, scheduleAssignments.itemId))
					.where(
						and(
							eq(scheduleItems.splitId, current.item.splitId),
							ne(scheduleItems.id, entry.entityId)
						)
					)
			: [];
		// Live bleibt: wer unterwegs dazukam oder fehlte, steht so da wie jetzt.
		const now = new Map(current.assignments.map((a) => [a.personId, a]));
		const keep = [
			...saved.assignments.filter(
				(a) => alive.has(a.personId) && !elsewhere.some((e) => e.personId === a.personId)
			),
			...current.assignments.filter(
				(a) => a.addedLive && !saved.assignments.some((s) => s.personId === a.personId)
			)
		];
		if (keep.length)
			await tx.insert(scheduleAssignments).values(
				keep.map((a) => ({
					itemId: entry.entityId,
					personId: a.personId,
					driver: a.driver,
					responsible: a.responsible,
					missed: (now.get(a.personId) ?? a).missed,
					addedLive: (now.get(a.personId) ?? a).addedLive
				}))
			);
		await touchItem(entry.entityId, by, tx);
		const when = new Date(entry.at).toLocaleString('de-DE', {
			day: '2-digit',
			month: '2-digit',
			hour: '2-digit',
			minute: '2-digit',
			timeZone: 'Europe/Berlin'
		});
		const diff = await describeItem(current, (await itemSnapshot(entry.entityId, tx))!, tx);
		await record(tx, {
			kind: 'item',
			entityId: entry.entityId,
			text: `Zurückgesetzt auf den Stand vor ${when}${diff ? `: ${diff}` : ''}`,
			by,
			eventId: current.item.eventId,
			before: current
		});
	});
	return entry.entityId;
}
