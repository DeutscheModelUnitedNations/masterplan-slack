import ExcelJS from 'exceljs';
import type { RowDataPacket } from 'mysql2';
import type { PoolConnection, ResultSetHeader } from 'mysql2/promise';
import type { ImportPayload, ImportSummary, RawSheet } from '$lib/import';
import { db } from './db';
import { listDays, listGroups, listItems, listLocations, listPeople, normalizeDate } from './schedule';

// ---- Einlesen ----------------------------------------------------------------

function pad(n: number): string {
	return String(n).padStart(2, '0');
}

// Zellwerte einheitlich als Text, damit die Spalten-Erkennung im Browser nicht
// zwischen Zahlen, Datumswerten, Formeln und Rich-Text unterscheiden muss.
function cellText(value: ExcelJS.CellValue): string {
	if (value == null) return '';
	if (value instanceof Date) {
		// Excel/Sheets speichern Uhrzeiten als Tagesbruchteil ab 1899-12-30;
		// exceljs liefert das als UTC-Date. Auf Minuten runden gegen Float-Reste.
		const minutes = Math.round(value.getTime() / 60000);
		const d = new Date(minutes * 60000);
		const time = `${pad(d.getUTCHours())}:${pad(d.getUTCMinutes())}`;
		if (d.getUTCFullYear() < 1901) return time;
		const date = `${d.getUTCFullYear()}-${pad(d.getUTCMonth() + 1)}-${pad(d.getUTCDate())}`;
		return time === '00:00' ? date : `${date} ${time}`;
	}
	if (typeof value === 'object') {
		if ('richText' in value) return value.richText.map((r) => r.text).join('').trim();
		if ('result' in value) return cellText(value.result as ExcelJS.CellValue);
		if ('text' in value) return String(value.text).trim();
		return '';
	}
	if (typeof value === 'boolean') return value ? '1' : '0';
	return String(value).trim();
}

export async function readWorkbook(data: ArrayBuffer): Promise<RawSheet[]> {
	const workbook = new ExcelJS.Workbook();
	try {
		await workbook.xlsx.load(data);
	} catch {
		throw new Error('Die Datei konnte nicht als Excel-Tabelle (.xlsx) gelesen werden.');
	}
	return workbook.worksheets
		.filter((ws) => ws.state === 'visible')
		.map((ws) => {
			const rows: string[][] = [];
			for (let r = 1; r <= ws.rowCount; r++) {
				const row = ws.getRow(r);
				const cells: string[] = [];
				for (let c = 1; c <= ws.columnCount; c++) cells.push(cellText(row.getCell(c).value));
				rows.push(cells);
			}
			// Leere Zeilen am Ende abschneiden (Sheets exportiert gern 1000 Zeilen).
			while (rows.length && rows[rows.length - 1].every((c) => !c)) rows.pop();
			return { name: ws.name, rows };
		});
}

// Google Sheets liefert ueber den Export-Link direkt eine .xlsx - das klappt ohne
// Service-Account, sofern das Sheet per "Jeder mit dem Link" freigegeben ist.
// Die URL wird nur aus der ID zusammengebaut, damit hier kein beliebiger Host
// abgefragt werden kann.
export async function fetchGoogleSheet(link: string): Promise<ArrayBuffer> {
	const id = /\/spreadsheets\/d\/([a-zA-Z0-9_-]+)/.exec(link)?.[1] ?? (/^[a-zA-Z0-9_-]{20,}$/.test(link) ? link : null);
	if (!id) throw new Error('Das sieht nicht nach einem Google-Sheets-Link aus.');
	const res = await fetch(`https://docs.google.com/spreadsheets/d/${id}/export?format=xlsx`);
	const type = res.headers.get('content-type') ?? '';
	if (!res.ok || type.includes('text/html')) {
		throw new Error(
			'Das Sheet konnte nicht geladen werden. Entweder in Google Sheets die Freigabe auf „Jeder mit dem Link“ stellen ' +
				'oder über Datei → Herunterladen → Microsoft Excel (.xlsx) exportieren und hier hochladen.'
		);
	}
	return res.arrayBuffer();
}

// ---- Import speichern --------------------------------------------------------

function key(name: string): string {
	return name.trim().toLowerCase();
}

async function ensureByName(
	existing: Map<string, number>,
	name: string,
	create: () => Promise<number>
): Promise<{ id: number; created: boolean }> {
	const found = existing.get(key(name));
	if (found != null) return { id: found, created: false };
	const id = await create();
	existing.set(key(name), id);
	return { id, created: true };
}

export async function importIntoConference(conferenceId: number, payload: ImportPayload): Promise<ImportSummary> {
	const pool = await db();
	const conn: PoolConnection = await pool.getConnection();
	const summary: ImportSummary = { days: 0, replacedDays: 0, items: 0, newPeople: 0, newLocations: 0, newGroups: 0 };

	const insert = async (sql: string, params: unknown[]) =>
		(await conn.execute<ResultSetHeader>(sql, params as never[]))[0].insertId;

	try {
		await conn.beginTransaction();

		// Personen: vorhandene per Name wiederverwenden, fehlende anlegen.
		const [peopleRows] = await conn.query<RowDataPacket[]>(
			'SELECT id, name, email FROM people WHERE conference_id = ?',
			[conferenceId]
		);
		const peopleIds = new Map(peopleRows.map((r) => [key(r.name), r.id as number]));
		const peopleWithEmail = new Set(peopleRows.filter((r) => r.email).map((r) => r.id as number));
		const personId = async (name: string, email: string | null = null) => {
			const { id, created } = await ensureByName(peopleIds, name, () =>
				insert('INSERT INTO people (conference_id, name, email) VALUES (?, ?, ?)', [conferenceId, name.trim(), email])
			);
			if (created) summary.newPeople++;
			else if (email && !peopleWithEmail.has(id)) {
				await conn.execute('UPDATE people SET email = ? WHERE id = ?', [email, id]);
			}
			return id;
		};

		const [locationRows] = await conn.query<RowDataPacket[]>(
			'SELECT id, name, lat FROM locations WHERE conference_id = ?',
			[conferenceId]
		);
		const locationIds = new Map(locationRows.map((r) => [key(r.name), r.id as number]));
		const locationsWithCoords = new Set(locationRows.filter((r) => r.lat != null).map((r) => r.id as number));
		const locationId = async (name: string, lat: number | null = null, lng: number | null = null) => {
			const { id, created } = await ensureByName(locationIds, name, () =>
				insert('INSERT INTO locations (conference_id, name, lat, lng) VALUES (?, ?, ?, ?)', [
					conferenceId,
					name.trim(),
					lat,
					lng
				])
			);
			if (created) summary.newLocations++;
			else if (lat != null && lng != null && !locationsWithCoords.has(id)) {
				await conn.execute('UPDATE locations SET lat = ?, lng = ? WHERE id = ?', [lat, lng, id]);
			}
			return id;
		};

		for (const p of payload.people) await personId(p.name, p.email);
		for (const l of payload.locations) await locationId(l.name, l.lat, l.lng);

		const [groupRows] = await conn.query<RowDataPacket[]>(
			'SELECT id, name FROM person_groups WHERE conference_id = ?',
			[conferenceId]
		);
		const groupIds = new Map(groupRows.map((r) => [key(r.name), r.id as number]));
		for (const g of payload.groups) {
			const { id, created } = await ensureByName(groupIds, g.name, () =>
				insert('INSERT INTO person_groups (conference_id, name) VALUES (?, ?)', [conferenceId, g.name.trim()])
			);
			if (created) summary.newGroups++;
			for (const name of g.people) {
				await conn.execute('INSERT IGNORE INTO person_group_members (group_id, person_id) VALUES (?, ?)', [
					id,
					await personId(name)
				]);
			}
		}

		const [dayRows] = await conn.query<RowDataPacket[]>(
			'SELECT id, label, sort_order FROM schedule_days WHERE conference_id = ?',
			[conferenceId]
		);
		let nextDayOrder = Math.max(-1, ...dayRows.map((r) => r.sort_order as number)) + 1;
		for (const day of payload.days) {
			if (payload.replaceExistingDays) {
				const same = dayRows.filter((r) => key(r.label) === key(day.label));
				for (const r of same) await conn.execute('DELETE FROM schedule_days WHERE id = ?', [r.id]);
				summary.replacedDays += same.length;
			}
			const dayId = await insert(
				'INSERT INTO schedule_days (conference_id, label, date, sort_order) VALUES (?, ?, ?, ?)',
				[conferenceId, day.label.trim(), normalizeDate(day.date), nextDayOrder++]
			);
			summary.days++;

			for (const [i, item] of day.items.entries()) {
				const locId = item.location ? await locationId(item.location) : null;
				const itemId = await insert(
					'INSERT INTO schedule_items (day_id, time, end_time, title, location_id, team_info, sort_order) VALUES (?, ?, ?, ?, ?, ?, ?)',
					[dayId, item.time, item.endTime || null, item.title, locId, item.teamInfo, i]
				);
				summary.items++;
				for (const name of item.people) {
					await conn.execute('INSERT IGNORE INTO schedule_assignments (item_id, person_id) VALUES (?, ?)', [
						itemId,
						await personId(name)
					]);
				}
			}
		}

		await conn.commit();
		return summary;
	} catch (e) {
		await conn.rollback();
		throw e;
	} finally {
		conn.release();
	}
}

// ---- Export ------------------------------------------------------------------
// Gleiches Format wie beim Import, damit eine exportierte Datei 1:1 (auch in
// eine andere Konferenz) wieder eingelesen werden kann.

function sheetName(name: string, used: Set<string>): string {
	const base = name.replace(/[[\]:*?/\\]/g, ' ').trim().slice(0, 31) || 'Tag';
	let candidate = base;
	for (let n = 2; used.has(candidate.toLowerCase()); n++) candidate = `${base.slice(0, 27)} (${n})`;
	used.add(candidate.toLowerCase());
	return candidate;
}

function styleHeader(ws: ExcelJS.Worksheet) {
	ws.getRow(1).font = { bold: true };
	ws.views = [{ state: 'frozen', ySplit: 1 }];
}

export async function exportConference(conferenceId: number): Promise<ArrayBuffer> {
	const [people, locations, groups, days] = await Promise.all([
		listPeople(conferenceId),
		listLocations(conferenceId),
		listGroups(conferenceId),
		listDays(conferenceId)
	]);
	const peopleById = new Map(people.map((p) => [p.id, p.name]));
	const workbook = new ExcelJS.Workbook();
	const used = new Set<string>(['personen', 'orte', 'gruppen']);

	for (const day of days) {
		const ws = workbook.addWorksheet(sheetName(day.label, used));
		ws.addRow(['Datum', 'Uhrzeit', 'Bis', 'Programmpunkt', 'Ort', 'Team Info', ...people.map((p) => p.name)]);
		for (const item of await listItems(day.id)) {
			const assigned = new Set(item.personIds);
			ws.addRow([
				day.date ?? '',
				item.time,
				item.endTime ?? '',
				item.title,
				item.location?.name ?? '',
				item.teamInfo ? 1 : '',
				...people.map((p) => (assigned.has(p.id) ? 1 : ''))
			]);
		}
		styleHeader(ws);
		ws.getColumn(4).width = 32;
		ws.getColumn(5).width = 20;
	}

	const peopleSheet = workbook.addWorksheet('Personen');
	peopleSheet.addRow(['Name', 'E-Mail']);
	people.forEach((p) => peopleSheet.addRow([p.name, p.email ?? '']));
	styleHeader(peopleSheet);

	const locationSheet = workbook.addWorksheet('Orte');
	locationSheet.addRow(['Name', 'Lat', 'Lng']);
	locations.forEach((l) => locationSheet.addRow([l.name, l.lat ?? '', l.lng ?? '']));
	styleHeader(locationSheet);

	// Gleiches Format wie das Mapping-Blatt der alten Google-Sheets.
	const groupSheet = workbook.addWorksheet('Gruppen');
	groupSheet.addRow(['Gruppe', 'Personen']);
	groups.forEach((g) => groupSheet.addRow([g.name, g.personIds.map((id) => peopleById.get(id)).filter(Boolean).join(';')]));
	styleHeader(groupSheet);

	return (await workbook.xlsx.writeBuffer()) as ArrayBuffer;
}
