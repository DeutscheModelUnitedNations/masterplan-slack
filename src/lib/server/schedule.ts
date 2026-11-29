import type { RowDataPacket } from 'mysql2';
import { bestSlackMatch, matchQuality } from '$lib/matching';
import type { Conference, Group, Location, MessageEntry, Person, ScheduleDay, ScheduleItem, SlackUser } from '$lib/types';
import { db } from './db';

// ---- Konferenzen -------------------------------------------------------------

export async function listConferences(): Promise<Conference[]> {
	const pool = await db();
	const [rows] = await pool.query<RowDataPacket[]>('SELECT id, name FROM conferences ORDER BY id DESC');
	return rows.map((r) => ({ id: r.id, name: r.name }));
}

export async function createConference(name: string): Promise<Conference> {
	const pool = await db();
	const [result] = await pool.execute<import('mysql2').ResultSetHeader>('INSERT INTO conferences (name) VALUES (?)', [
		name
	]);
	return { id: result.insertId, name };
}

export async function renameConference(id: number, name: string): Promise<void> {
	const pool = await db();
	await pool.execute('UPDATE conferences SET name = ? WHERE id = ?', [name, id]);
}

export async function deleteConference(id: number): Promise<void> {
	const pool = await db();
	await pool.execute('DELETE FROM conferences WHERE id = ?', [id]);
}

// ---- Personen -------------------------------------------------------------

export async function listPeople(conferenceId: number): Promise<Person[]> {
	const pool = await db();
	const [rows] = await pool.query<RowDataPacket[]>(
		'SELECT id, conference_id, name, email FROM people WHERE conference_id = ? ORDER BY name',
		[conferenceId]
	);
	return rows.map((r) => ({ id: r.id, conferenceId: r.conference_id, name: r.name, email: r.email }));
}

export async function createPerson(conferenceId: number, name: string, email: string | null): Promise<Person> {
	const pool = await db();
	const [result] = await pool.execute<import('mysql2').ResultSetHeader>(
		'INSERT INTO people (conference_id, name, email) VALUES (?, ?, ?)',
		[conferenceId, name, email || null]
	);
	return { id: result.insertId, conferenceId, name, email };
}

export async function updatePerson(id: number, name: string, email: string | null): Promise<void> {
	const pool = await db();
	await pool.execute('UPDATE people SET name = ?, email = ? WHERE id = ?', [name, email || null, id]);
}

export async function deletePerson(id: number): Promise<void> {
	const pool = await db();
	await pool.execute('DELETE FROM people WHERE id = ?', [id]);
}

// Alle Personen-Eintraege (einer pro Konferenz) mit genau dieser, explizit
// hinterlegten E-Mail - neueste Konferenz zuerst. Bewusst kein Raten ueber das
// Namensschema: ein falscher Treffer wuerde fremde Zeitplaene aller Jahrgaenge
// offenlegen. Ohne hinterlegte E-Mail gibt es keinen Zugriff.
export async function findPeopleForEmail(email: string): Promise<{ person: Person; conference: Conference }[]> {
	const pool = await db();
	const [rows] = await pool.query<RowDataPacket[]>(
		`SELECT p.id, p.conference_id, p.name, p.email, c.name AS conference_name
		   FROM people p JOIN conferences c ON c.id = p.conference_id
		  WHERE LOWER(TRIM(p.email)) = ?
		  ORDER BY c.id DESC`,
		[email.trim().toLowerCase()]
	);
	return rows.map((r) => ({
		person: { id: r.id, conferenceId: r.conference_id, name: r.name, email: r.email },
		conference: { id: r.conference_id, name: r.conference_name }
	}));
}

// ---- Locations (fuer die OSM-Karte) -----------------------------------------

export async function listLocations(conferenceId?: number): Promise<Location[]> {
	const pool = await db();
	const [rows] = conferenceId
		? await pool.query<RowDataPacket[]>(
				'SELECT id, conference_id, name, lat, lng FROM locations WHERE conference_id = ? ORDER BY name',
				[conferenceId]
			)
		: await pool.query<RowDataPacket[]>('SELECT id, conference_id, name, lat, lng FROM locations ORDER BY name');
	return rows.map((r) => ({ id: r.id, conferenceId: r.conference_id, name: r.name, lat: r.lat, lng: r.lng }));
}

export async function createLocation(
	conferenceId: number,
	name: string,
	lat: number | null,
	lng: number | null
): Promise<Location> {
	const pool = await db();
	const [result] = await pool.execute<import('mysql2').ResultSetHeader>(
		'INSERT INTO locations (conference_id, name, lat, lng) VALUES (?, ?, ?, ?)',
		[conferenceId, name, lat, lng]
	);
	return { id: result.insertId, conferenceId, name, lat, lng };
}

export async function updateLocation(id: number, name: string, lat: number | null, lng: number | null): Promise<void> {
	const pool = await db();
	await pool.execute('UPDATE locations SET name = ?, lat = ?, lng = ? WHERE id = ?', [name, lat, lng, id]);
}

export async function deleteLocation(id: number): Promise<void> {
	const pool = await db();
	await pool.execute('DELETE FROM locations WHERE id = ?', [id]);
}

// ---- Gruppen (bequemes Bulk-Zuordnen mehrerer Personen) ----------------------

export async function listGroups(conferenceId?: number): Promise<Group[]> {
	const pool = await db();
	const [groups] = conferenceId
		? await pool.query<RowDataPacket[]>(
				'SELECT id, conference_id, name FROM person_groups WHERE conference_id = ? ORDER BY name',
				[conferenceId]
			)
		: await pool.query<RowDataPacket[]>('SELECT id, conference_id, name FROM person_groups ORDER BY name');
	if (groups.length === 0) return [];

	const [members] = await pool.query<RowDataPacket[]>(
		'SELECT group_id, person_id FROM person_group_members WHERE group_id IN (?)',
		[groups.map((g) => g.id)]
	);
	const byGroup = new Map<number, number[]>();
	for (const m of members) {
		const list = byGroup.get(m.group_id) ?? [];
		list.push(m.person_id);
		byGroup.set(m.group_id, list);
	}
	return groups.map((g) => ({ id: g.id, conferenceId: g.conference_id, name: g.name, personIds: byGroup.get(g.id) ?? [] }));
}

export async function createGroup(conferenceId: number, name: string): Promise<Group> {
	const pool = await db();
	const [result] = await pool.execute<import('mysql2').ResultSetHeader>(
		'INSERT INTO person_groups (conference_id, name) VALUES (?, ?)',
		[conferenceId, name]
	);
	return { id: result.insertId, conferenceId, name, personIds: [] };
}

export async function renameGroup(id: number, name: string): Promise<void> {
	const pool = await db();
	await pool.execute('UPDATE person_groups SET name = ? WHERE id = ?', [name, id]);
}

export async function deleteGroup(id: number): Promise<void> {
	const pool = await db();
	await pool.execute('DELETE FROM person_groups WHERE id = ?', [id]);
}

export async function setGroupMember(groupId: number, personId: number, member: boolean): Promise<void> {
	const pool = await db();
	if (member) {
		await pool.execute('INSERT IGNORE INTO person_group_members (group_id, person_id) VALUES (?, ?)', [
			groupId,
			personId
		]);
	} else {
		await pool.execute('DELETE FROM person_group_members WHERE group_id = ? AND person_id = ?', [
			groupId,
			personId
		]);
	}
}

// ---- Tage -------------------------------------------------------------------

// Datum per DATE_FORMAT als String holen - mysql2 wuerde DATE sonst in ein
// Date-Objekt in Server-Zeitzone wandeln und damit ggf. um einen Tag verschieben.
const DAY_COLUMNS = "id, conference_id, label, DATE_FORMAT(date, '%Y-%m-%d') AS date, sort_order";
// Datierte Tage chronologisch, undatierte danach in Anlage-Reihenfolge.
const DAY_ORDER = 'ORDER BY date IS NULL, date, sort_order, id';

function toDay(r: RowDataPacket): ScheduleDay {
	return { id: r.id, conferenceId: r.conference_id, label: r.label, date: r.date ?? null, sortOrder: r.sort_order };
}

export function normalizeDate(date: string | null | undefined): string | null {
	return date && /^\d{4}-\d{2}-\d{2}$/.test(date) ? date : null;
}

export async function listDays(conferenceId?: number): Promise<ScheduleDay[]> {
	const pool = await db();
	const [rows] = conferenceId
		? await pool.query<RowDataPacket[]>(
				`SELECT ${DAY_COLUMNS} FROM schedule_days WHERE conference_id = ? ${DAY_ORDER}`,
				[conferenceId]
			)
		: await pool.query<RowDataPacket[]>(`SELECT ${DAY_COLUMNS} FROM schedule_days ${DAY_ORDER}`);
	return rows.map(toDay);
}

export async function createDay(conferenceId: number, label: string, date: string | null = null): Promise<ScheduleDay> {
	const pool = await db();
	const [[{ maxOrder }]] = await pool.query<RowDataPacket[]>(
		'SELECT COALESCE(MAX(sort_order), -1) + 1 AS maxOrder FROM schedule_days WHERE conference_id = ?',
		[conferenceId]
	);
	const [result] = await pool.execute<import('mysql2').ResultSetHeader>(
		'INSERT INTO schedule_days (conference_id, label, date, sort_order) VALUES (?, ?, ?, ?)',
		[conferenceId, label, normalizeDate(date), maxOrder]
	);
	return { id: result.insertId, conferenceId, label, date: normalizeDate(date), sortOrder: maxOrder };
}

export async function updateDay(id: number, label: string, date: string | null): Promise<void> {
	const pool = await db();
	await pool.execute('UPDATE schedule_days SET label = ?, date = ? WHERE id = ?', [label, normalizeDate(date), id]);
}

export async function deleteDay(id: number): Promise<void> {
	const pool = await db();
	await pool.execute('DELETE FROM schedule_days WHERE id = ?', [id]);
}

// ---- Programmpunkte + Zuordnungen -------------------------------------------

export async function listItems(dayId: number): Promise<ScheduleItem[]> {
	const pool = await db();
	const [items] = await pool.query<RowDataPacket[]>(
		`SELECT si.id, si.day_id, si.time, si.end_time, si.title, si.team_info, si.sort_order,
		        l.id AS loc_id, l.conference_id AS loc_conference_id, l.name AS loc_name, l.lat AS loc_lat, l.lng AS loc_lng
		 FROM schedule_items si
		 LEFT JOIN locations l ON l.id = si.location_id
		 WHERE si.day_id = ?
		 ORDER BY si.sort_order, si.id`,
		[dayId]
	);
	if (items.length === 0) return [];

	const [assignments] = await pool.query<RowDataPacket[]>(
		'SELECT item_id, person_id FROM schedule_assignments WHERE item_id IN (?)',
		[items.map((i) => i.id)]
	);
	const personsByItem = new Map<number, number[]>();
	for (const a of assignments) {
		const list = personsByItem.get(a.item_id) ?? [];
		list.push(a.person_id);
		personsByItem.set(a.item_id, list);
	}

	return items.map((i) => ({
		id: i.id,
		dayId: i.day_id,
		time: i.time,
		endTime: i.end_time,
		title: i.title,
		locationId: i.loc_id,
		location: i.loc_id
			? { id: i.loc_id, conferenceId: i.loc_conference_id, name: i.loc_name, lat: i.loc_lat, lng: i.loc_lng }
			: null,
		teamInfo: Boolean(i.team_info),
		sortOrder: i.sort_order,
		personIds: personsByItem.get(i.id) ?? []
	}));
}

interface ItemInput {
	dayId: number;
	time: string;
	endTime: string | null;
	title: string;
	locationId: number | null;
	teamInfo: boolean;
}

export async function createItem(input: ItemInput): Promise<number> {
	const pool = await db();
	const [[{ maxOrder }]] = await pool.query<RowDataPacket[]>(
		'SELECT COALESCE(MAX(sort_order), -1) + 1 AS maxOrder FROM schedule_items WHERE day_id = ?',
		[input.dayId]
	);
	const [result] = await pool.execute<import('mysql2').ResultSetHeader>(
		'INSERT INTO schedule_items (day_id, time, end_time, title, location_id, team_info, sort_order) VALUES (?, ?, ?, ?, ?, ?, ?)',
		[input.dayId, input.time, input.endTime || null, input.title, input.locationId, input.teamInfo, maxOrder]
	);
	return result.insertId;
}

// Wiederkehrende Ereignisse: derselbe Programmpunkt wird 1:1 auf mehreren Tagen
// angelegt, statt ein eigenes Wiederholungsregel-Modell einzufuehren - passt zum
// bestehenden "ein Tag = eine Liste von Punkten"-Schema.
export async function createItemOnDays(dayIds: number[], input: Omit<ItemInput, 'dayId'>): Promise<number[]> {
	const ids: number[] = [];
	for (const dayId of dayIds) {
		ids.push(await createItem({ ...input, dayId }));
	}
	return ids;
}

export async function updateItem(id: number, input: ItemInput): Promise<void> {
	const pool = await db();
	await pool.execute(
		'UPDATE schedule_items SET time = ?, end_time = ?, title = ?, location_id = ?, team_info = ? WHERE id = ?',
		[input.time, input.endTime || null, input.title, input.locationId, input.teamInfo, id]
	);
}

export async function deleteItem(id: number): Promise<void> {
	const pool = await db();
	await pool.execute('DELETE FROM schedule_items WHERE id = ?', [id]);
}

export async function setAssignment(itemId: number, personId: number, assigned: boolean): Promise<void> {
	const pool = await db();
	if (assigned) {
		await pool.execute('INSERT IGNORE INTO schedule_assignments (item_id, person_id) VALUES (?, ?)', [
			itemId,
			personId
		]);
	} else {
		await pool.execute('DELETE FROM schedule_assignments WHERE item_id = ? AND person_id = ?', [itemId, personId]);
	}
}

// ---- Nachrichten aus dem Zeitplan bauen -------------------------------------

function formatMessageBody(items: ScheduleItem[], people: Person[], showTeamColumn: boolean): string {
	const peopleById = new Map(people.map((p) => [p.id, p.name]));
	const header = ['Uhrzeit', 'Programmpunkt', 'Ort', ...(showTeamColumn ? ['Team'] : [])];
	const rows = items.map((item) => {
		const team =
			showTeamColumn && item.teamInfo
				? `(${item.personIds.map((id) => peopleById.get(id)).filter(Boolean).join(',')})`
				: '';
		const timeLabel = item.endTime ? `${item.time || '-'}–${item.endTime}` : item.time || '-';
		return [timeLabel, item.title || '-', item.location?.name || '-', ...(showTeamColumn ? [team] : [])];
	});
	return [header.join('\t'), ...rows.map((r) => r.join('\t'))].join('\n');
}

function formatDateDE(iso: string): string {
	const [y, m, d] = iso.split('-');
	return `${d}.${m}.${y}`;
}

export async function buildMessagesForDay(dayId: number, slackUsers: SlackUser[]): Promise<MessageEntry[]> {
	const [day, items] = await Promise.all([listDays().then((days) => days.find((d) => d.id === dayId)), listItems(dayId)]);
	if (!day) throw new Error('Tag nicht gefunden.');

	const people = await listPeople(day.conferenceId);
	const showTeamColumn = items.some((i) => i.teamInfo);

	return people.map((person) => {
		const relevantItems = items
			.filter((i) => i.personIds.includes(person.id))
			.sort((a, b) => a.sortOrder - b.sortOrder);

		const bm = bestSlackMatch(person.name, slackUsers);
		return {
			personName: person.name,
			nameSlack: bm.name,
			matchScore: bm.score,
			matchQuality: matchQuality(bm.score),
			nItems: relevantItems.length,
			include: true,
			messageHead: `Zeitplan für ${person.name}\nTag: ${day.label}${day.date ? ` (${formatDateDE(day.date)})` : ''}`,
			messageBody: formatMessageBody(relevantItems, people, showTeamColumn)
		} satisfies MessageEntry;
	});
}

// ---- Read-only Ansicht fuer Nicht-Admins ------------------------------------

export interface PersonalScheduleDay {
	day: ScheduleDay;
	items: ScheduleItem[];
}

export async function getPersonalSchedule(personId: number, conferenceId: number): Promise<PersonalScheduleDay[]> {
	const days = await listDays(conferenceId);
	const perDay = await Promise.all(
		days.map(async (day) => ({
			day,
			items: (await listItems(day.id)).filter((i) => i.personIds.includes(personId))
		}))
	);
	return perDay.filter((d) => d.items.length > 0);
}
