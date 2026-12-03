import { createSign } from 'node:crypto';
import { env } from '$env/dynamic/private';
import ExcelJS from 'exceljs';
import type { RowDataPacket } from 'mysql2';
import type { PoolConnection, ResultSetHeader } from 'mysql2/promise';
import type { ImportPayload, ImportSummary, RawSheet } from '$lib/import';
import { expectedLocalPart } from '$lib/matching';
import { db, POOL_EXPR, POOL_OF_CONFERENCE } from './db';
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
			// Einmal lesen: exceljs berechnet columnCount bei jedem Zugriff neu über alle Zeilen -
			// in der Schleifenbedingung machte das einen Google-Masterplan von 25 ms zu ~4 Minuten.
			const rowCount = ws.rowCount;
			const columnCount = ws.columnCount;
			for (let r = 1; r <= rowCount; r++) {
				const row = ws.getRow(r);
				const cells: string[] = [];
				for (let c = 1; c <= columnCount; c++) cells.push(cellText(row.getCell(c).value));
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
// Optionaler Google-Service-Account wie im alten Tool (GOOGLEAUTH_EMAIL/-SECRET).
// Ist er gesetzt, reicht es, das Sheet fuer diese Adresse freizugeben; sonst
// muss es "Jeder mit dem Link" sein.
export function googleServiceAccount(): string | null {
	return env.GOOGLEAUTH_EMAIL && env.GOOGLEAUTH_SECRET ? env.GOOGLEAUTH_EMAIL : null;
}

function base64url(data: string | Buffer): string {
	return Buffer.from(data).toString('base64url');
}

// OAuth-Token per signiertem JWT (Service-Account-Flow), ohne extra Google-Bibliothek.
async function googleAccessToken(email: string): Promise<string> {
	const now = Math.floor(Date.now() / 1000);
	const unsigned = `${base64url(JSON.stringify({ alg: 'RS256', typ: 'JWT' }))}.${base64url(
		JSON.stringify({
			iss: email,
			scope: 'https://www.googleapis.com/auth/drive.readonly',
			aud: 'https://oauth2.googleapis.com/token',
			iat: now,
			exp: now + 3600
		})
	)}`;
	// Aus .env kommt der Key oft mit literalen "\n" statt Zeilenumbruechen.
	const key = env.GOOGLEAUTH_SECRET!.replace(/\\n/g, '\n');
	const signature = createSign('RSA-SHA256').update(unsigned).sign(key, 'base64url');

	const res = await fetch('https://oauth2.googleapis.com/token', {
		method: 'POST',
		body: new URLSearchParams({
			grant_type: 'urn:ietf:params:oauth:grant-type:jwt-bearer',
			assertion: `${unsigned}.${signature}`
		})
	});
	if (!res.ok) throw new Error(`Google-Login mit ${email} fehlgeschlagen: ${await res.text()}`);
	return ((await res.json()) as { access_token: string }).access_token;
}

export async function fetchGoogleSheet(link: string): Promise<ArrayBuffer> {
	const id = /\/spreadsheets\/d\/([a-zA-Z0-9_-]+)/.exec(link)?.[1] ?? (/^[a-zA-Z0-9_-]{20,}$/.test(link) ? link : null);
	if (!id) throw new Error('Das sieht nicht nach einem Google-Sheets-Link aus.');
	const account = googleServiceAccount();
	const headers: Record<string, string> = account ? { authorization: `Bearer ${await googleAccessToken(account)}` } : {};
	const res = await fetch(`https://docs.google.com/spreadsheets/d/${id}/export?format=xlsx`, { headers });
	const type = res.headers.get('content-type') ?? '';
	if (!res.ok || type.includes('text/html')) {
		const share = account
			? `Das Sheet für ${account} (Betrachter reicht) oder für „Jeder mit dem Link“ freigeben`
			: 'Entweder in Google Sheets die Freigabe auf „Jeder mit dem Link“ stellen';
		throw new Error(
			`Das Sheet konnte nicht geladen werden. ${share} ` +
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
			`SELECT id, name, email FROM people WHERE pool = (${POOL_OF_CONFERENCE})`,
			[conferenceId]
		);
		const peopleIds = new Map(peopleRows.map((r) => [key(r.name), r.id as number]));
		const peopleWithEmail = new Set(peopleRows.filter((r) => r.email).map((r) => r.id as number));
		const usedEmails = new Set(
			[...peopleRows.map((r) => r.email), ...payload.people.map((p) => p.email)]
				.filter(Boolean)
				.map((e) => String(e).toLowerCase())
		);
		// Neue Personen ohne E-Mail bekommen v.nachname@dmun.de - nur bei Vor- und Nachname
		// und nur, wenn die Adresse in der Konferenz noch frei ist (UNIQUE-Key).
		const guessEmail = (name: string) => {
			if (name.trim().split(/\s+/).length < 2) return null;
			const guess = `${expectedLocalPart(name)}@dmun.de`;
			return usedEmails.has(guess) ? null : guess;
		};
		const personId = async (name: string, email: string | null = null) => {
			const { id, created } = await ensureByName(peopleIds, name, () => {
				const finalEmail = email || guessEmail(name);
				if (finalEmail) usedEmails.add(finalEmail.toLowerCase());
				return insert(`INSERT INTO people (pool, name, email) SELECT ${POOL_EXPR}, ?, ? FROM conferences c WHERE c.id = ?`, [
					name.trim(),
					finalEmail,
					conferenceId
				]);
			});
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
