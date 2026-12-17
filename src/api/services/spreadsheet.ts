import { createSign } from 'node:crypto';
import { env } from '$env/dynamic/private';
import ExcelJS from 'exceljs';
import { eq } from 'drizzle-orm';
import type { ImportPayload, ImportSummary, RawSheet } from '$lib/import';
import { expectedLocalPart } from '$lib/matching';
import { db, schema } from '$api/db/db';
import { getEvent } from './events';
import { listPeople } from './people';
import { listGroups, listLocations } from './places';
import { createDay, createItem, listDays, listItems, parseTime } from './schedule';

const { groupMembers, groups, locations, people, scheduleAssignments, scheduleDays } = schema;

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

// Alles in einer Transaktion: Personen, Orte und Gruppen per Name wiederverwenden, fehlende anlegen;
// gleichnamige Tage auf Wunsch vorher ersetzen.
export async function importIntoEvent(eventId: number, payload: ImportPayload): Promise<ImportSummary> {
	const { editionId } = await getEvent(eventId);
	const summary: ImportSummary = { days: 0, replacedDays: 0, items: 0, newPeople: 0, newLocations: 0, newGroups: 0 };

	await db.transaction(async (tx) => {
		const existingPeople = await tx.select().from(people).where(eq(people.editionId, editionId));
		const peopleIds = new Map(existingPeople.map((p) => [key(p.name), p.id]));
		const peopleWithEmail = new Set(existingPeople.filter((p) => p.email).map((p) => p.id));
		const usedEmails = new Set(
			[...existingPeople.map((p) => p.email), ...payload.people.map((p) => p.email)].filter(Boolean).map((e) => String(e).toLowerCase())
		);
		// Neue Personen ohne E-Mail bekommen v.nachname@dmun.de - nur bei Vor- und Nachname und nur,
		// wenn die Adresse im Jahrgang noch frei ist.
		const guessEmail = (name: string) => {
			if (name.trim().split(/\s+/).length < 2) return null;
			const guess = `${expectedLocalPart(name)}@dmun.de`;
			return usedEmails.has(guess) ? null : guess;
		};
		const personId = async (name: string, email: string | null = null) => {
			const found = peopleIds.get(key(name));
			const normalized = email?.trim().toLowerCase() || null;
			if (found != null) {
				if (normalized && !peopleWithEmail.has(found) && !usedEmails.has(normalized)) {
					await tx.update(people).set({ email: normalized }).where(eq(people.id, found));
					peopleWithEmail.add(found);
					usedEmails.add(normalized);
				}
				return found;
			}
			const finalEmail = normalized || guessEmail(name);
			if (finalEmail) usedEmails.add(finalEmail);
			const [row] = await tx.insert(people).values({ editionId, name: name.trim(), email: finalEmail }).returning({ id: people.id });
			peopleIds.set(key(name), row.id);
			summary.newPeople++;
			return row.id;
		};

		const existingLocations = await listLocations(eventId, tx);
		const locationIds = new Map(existingLocations.map((l) => [key(l.name), l.id]));
		const locationsWithCoords = new Set(existingLocations.filter((l) => l.lat != null).map((l) => l.id));
		const locationId = async (name: string, lat: number | null = null, lng: number | null = null) => {
			const found = locationIds.get(key(name));
			if (found != null) {
				if (lat != null && lng != null && !locationsWithCoords.has(found)) {
					await tx.update(locations).set({ lat, lng }).where(eq(locations.id, found));
					locationsWithCoords.add(found);
				}
				return found;
			}
			const [row] = await tx.insert(locations).values({ eventId, name: name.trim(), lat, lng }).returning({ id: locations.id });
			locationIds.set(key(name), row.id);
			summary.newLocations++;
			return row.id;
		};

		for (const p of payload.people) await personId(p.name, p.email);
		for (const l of payload.locations) await locationId(l.name, l.lat, l.lng);
		// „Übergeordnet“: nur Orte ohne Eltern-Ort bekommen einen, und nur ohne Zyklus.
		const parents = new Map((await listLocations(eventId, tx)).map((l) => [l.id, l.parentId]));
		for (const l of payload.locations) {
			if (!l.parent) continue;
			const id = locationIds.get(key(l.name))!;
			const parentId = locationIds.get(key(l.parent)) ?? (await locationId(l.parent));
			if (parents.get(id) != null) continue;
			let cur: number | null | undefined = parentId;
			while (cur != null && cur !== id) cur = parents.get(cur);
			if (cur === id) continue;
			parents.set(id, parentId);
			await tx.update(locations).set({ parentId }).where(eq(locations.id, id));
		}

		const groupIds = new Map((await listGroups(eventId, tx)).map((g) => [key(g.name), g.id]));
		for (const g of payload.groups) {
			let id = groupIds.get(key(g.name));
			if (id == null) {
				[{ id }] = await tx.insert(groups).values({ eventId, name: g.name.trim() }).returning({ id: groups.id });
				groupIds.set(key(g.name), id);
				summary.newGroups++;
			}
			for (const name of g.people) {
				await tx.insert(groupMembers).values({ groupId: id, personId: await personId(name) }).onConflictDoNothing();
			}
		}

		const existingDays = await listDays(eventId, tx);
		for (const day of payload.days) {
			// Ein Tag im Planungsmodus darf durch einen Import nicht sichtbar werden.
			let planning = false;
			if (payload.replaceExistingDays) {
				const same = existingDays.filter((d) => key(d.label) === key(day.label));
				for (const d of same) await tx.delete(scheduleDays).where(eq(scheduleDays.id, d.id));
				planning = same.some((d) => d.planning);
				summary.replacedDays += same.length;
			}
			const created = await createDay(eventId, day.label, day.date, tx, planning);
			summary.days++;

			for (const [i, item] of day.items.entries()) {
				const itemId = await createItem(
					created,
					{
						time: parseTimeOrNull(item.time),
						endTime: parseTimeOrNull(item.endTime),
						timeNote: item.timeNote,
						// „*Titel“ kennzeichnet einen Hinweis
						title: item.title.replace(/^\*+\s*(?=\S)/, ''),
						info: item.title.startsWith('*'),
						locationId: item.location ? await locationId(item.location) : null,
						teamInfo: item.teamInfo
					},
					tx,
					i
				);
				summary.items++;
				for (const name of item.people) {
					await tx.insert(scheduleAssignments).values({ itemId, personId: await personId(name) }).onConflictDoNothing();
				}
			}
		}
	});
	return summary;
}

// Der Browser liefert schon "HH:MM" oder null - Unsinn wird hier still verworfen statt den ganzen
// Import abzubrechen.
function parseTimeOrNull(value: string | null): string | null {
	try {
		return parseTime(value);
	} catch {
		return null;
	}
}

// ---- Export ------------------------------------------------------------------
// Gleiches Format wie beim Import, damit eine exportierte Datei 1:1 (auch in eine andere
// Veranstaltung) wieder eingelesen werden kann.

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

export async function exportEvent(eventId: number): Promise<ArrayBuffer> {
	const [persons, locationList, groupList, days] = await Promise.all([listPeople(eventId), listLocations(eventId), listGroups(eventId), listDays(eventId)]);
	const items = await listItems(days.map((d) => d.id));
	const peopleById = new Map(persons.map((p) => [p.id, p.name]));
	const workbook = new ExcelJS.Workbook();
	const used = new Set<string>(['personen', 'orte', 'gruppen']);

	for (const day of days) {
		const ws = workbook.addWorksheet(sheetName(day.label, used));
		ws.addRow(['Datum', 'Uhrzeit', 'Bis', 'Zeit-Hinweis', 'Programmpunkt', 'Ort', 'Team Info', ...persons.map((p) => p.name)]);
		for (const item of items.filter((i) => i.dayId === day.id)) {
			const assigned = new Set(item.personIds);
			ws.addRow([
				day.date ?? '',
				item.time ?? '',
				item.endTime ?? '',
				item.timeNote ?? '',
				item.info ? `*${item.title}` : item.title,
				item.location?.name ?? '',
				item.teamInfo ? 1 : '',
				...persons.map((p) => (assigned.has(p.id) ? 1 : ''))
			]);
		}
		styleHeader(ws);
		ws.getColumn(5).width = 32;
		ws.getColumn(6).width = 20;
	}

	const peopleSheet = workbook.addWorksheet('Personen');
	peopleSheet.addRow(['Name', 'E-Mail']);
	persons.forEach((p) => peopleSheet.addRow([p.name, p.email ?? '']));
	styleHeader(peopleSheet);

	const locationSheet = workbook.addWorksheet('Orte');
	locationSheet.addRow(['Name', 'Lat', 'Lng', 'Übergeordnet']);
	const locationNames = new Map(locationList.map((l) => [l.id, l.name]));
	locationList.forEach((l) => locationSheet.addRow([l.name, l.lat ?? '', l.lng ?? '', (l.parentId != null && locationNames.get(l.parentId)) || '']));
	styleHeader(locationSheet);

	// Gleiches Format wie das Mapping-Blatt der alten Google-Sheets.
	const groupSheet = workbook.addWorksheet('Gruppen');
	groupSheet.addRow(['Gruppe', 'Personen']);
	// Mitglieder alphabetisch, damit Export -> Import -> Export dieselbe Datei ergibt.
	groupList.forEach((g) =>
		groupSheet.addRow([
			g.name,
			g.personIds
				.map((id) => peopleById.get(id))
				.filter((n): n is string => !!n)
				.sort((a, b) => a.localeCompare(b, 'de'))
				.join(';')
		])
	);
	styleHeader(groupSheet);

	return (await workbook.xlsx.writeBuffer()) as ArrayBuffer;
}
