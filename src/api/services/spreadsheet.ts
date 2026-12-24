import { createSign, randomUUID } from 'node:crypto';
import * as env from '$app/env/private';
import ExcelJS from 'exceljs';
import { error } from '@sveltejs/kit';
import { eq, inArray } from 'drizzle-orm';
import type { ImportPayload, ImportResult, ImportSummary, RawSheet } from '#lib/import.ts';
import { ancestry, indexLocations, locationPath } from '#lib/locations.ts';
import { presencesFromText, presencesToText } from '#lib/presence.ts';
import { SHUTTLE_DETAILS, isShuttle } from '#lib/shuttles.ts';
import { count } from '#lib/utils/count.ts';
import { db, schema } from '#api/db/db.ts';
import { getEvent } from './events';
import { listPeople, setPresences } from './people';
import { listGroups, listLocations } from './places';
import { createDay, createItem, listDays, listItems, parseTime } from './schedule';

const {
	groupMembers,
	groups,
	locations,
	people,
	scheduleAssignments,
	scheduleDays,
	scheduleItems,
	shuttleMessages,
	vehicles
} = schema;
const PATH = ' › ';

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
		if ('richText' in value)
			return value.richText
				.map((r) => r.text)
				.join('')
				.trim();
		if ('result' in value) return cellText(value.result as ExcelJS.CellValue);
		// Bei teils formatierten Links ist auch der Text wieder Rich-Text
		if ('text' in value) return cellText(value.text as ExcelJS.CellValue);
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
async function googleAccessToken(
	email: string,
	scope = 'https://www.googleapis.com/auth/drive.readonly'
): Promise<string> {
	const now = Math.floor(Date.now() / 1000);
	const unsigned = `${base64url(JSON.stringify({ alg: 'RS256', typ: 'JWT' }))}.${base64url(
		JSON.stringify({
			iss: email,
			scope,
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

function sheetId(link: string): string {
	const id =
		/\/spreadsheets\/d\/([a-zA-Z0-9_-]+)/.exec(link)?.[1] ??
		(/^[a-zA-Z0-9_-]{20,}$/.test(link) ? link : null);
	if (!id) throw new Error('Das sieht nicht nach einem Google-Sheets-Link aus.');
	return id;
}

export async function fetchGoogleSheet(link: string): Promise<ArrayBuffer> {
	const id = sheetId(link);
	const account = googleServiceAccount();
	const headers: Record<string, string> = account
		? { authorization: `Bearer ${await googleAccessToken(account)}` }
		: {};
	const res = await fetch(`https://docs.google.com/spreadsheets/d/${id}/export?format=xlsx`, {
		headers
	});
	const type = res.headers.get('content-type') ?? '';
	if (!res.ok || type.includes('text/html')) {
		const share = account
			? `Das Sheet für ${account} (Lesezugriff reicht) oder für „Jeder mit dem Link“ freigeben`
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

// „*Titel“ kennzeichnet einen Hinweis, „#Titel“ eine Aufgabe; Fahrten sind immer Termine
const plainTitle = (title: string) => title.replace(/^(\*+|#)\s*(?=\S)/, '');

// Alles in einer Transaktion: Personen, Orte und Gruppen per Name wiederverwenden, fehlende anlegen;
// gleichnamige Tage auf Wunsch vorher ersetzen.
export async function importIntoEvent(
	eventId: number,
	payload: ImportPayload
): Promise<ImportResult> {
	const { editionId } = await getEvent(eventId);
	if (payload.replaceExistingDays && !payload.confirmed) {
		const losses = await importLosses(eventId, payload);
		if (losses.length) return { losses };
	}
	const summary: ImportSummary = {
		days: 0,
		replacedDays: 0,
		items: 0,
		newPeople: 0,
		newLocations: 0,
		newGroups: 0,
		ambiguousLocations: [],
		unknownVehicles: []
	};

	await db.transaction(async (tx) => {
		const existingPeople = await tx.select().from(people).where(eq(people.editionId, editionId));
		const peopleIds = new Map(existingPeople.map((p) => [key(p.name), p.id]));
		const peopleWithEmail = new Set(existingPeople.filter((p) => p.email).map((p) => p.id));
		const emailOwner = new Map(
			existingPeople.flatMap((p) => (p.email ? [[p.email, p.name] as const] : []))
		);
		// Nur ausdrücklich angegebene E-Mails. Geraten wird nicht: die E-Mail entscheidet, wer den Plan sieht.
		const claim = (email: string, name: string) => {
			const owner = emailOwner.get(email);
			if (owner)
				error(
					400,
					`Nichts importiert: Die E-Mail ${email} von „${name.trim()}“ gehört in diesem Jahrgang schon „${owner}“. Bitte Name oder E-Mail in der Tabelle anpassen.`
				);
			emailOwner.set(email, name.trim());
			return email;
		};
		const personId = async (name: string, email: string | null = null) => {
			const found = peopleIds.get(key(name));
			const normalized = email?.trim().toLowerCase() || null;
			if (found != null) {
				if (normalized && !peopleWithEmail.has(found)) {
					await tx
						.update(people)
						.set({ email: claim(normalized, name) })
						.where(eq(people.id, found));
					peopleWithEmail.add(found);
				}
				return found;
			}
			const [row] = await tx
				.insert(people)
				.values({ editionId, name: name.trim(), email: normalized && claim(normalized, name) })
				.returning({ id: people.id });
			peopleIds.set(key(name), row.id);
			if (normalized) peopleWithEmail.add(row.id);
			summary.newPeople++;
			return row.id;
		};

		const locs = (await listLocations(eventId, tx)).map((l) => ({
			id: l.id,
			eventId: l.eventId,
			name: l.name,
			parentId: l.parentId,
			lat: l.lat,
			lng: l.lng
		}));
		const ambiguous = new Set<string>();
		const known = new Map<string, number>();
		// Ort zu „Plenarsaal“ oder „Landtag › Plenarsaal“; was fehlt, wird samt übergeordneten Orten angelegt.
		const locationId = async (label: string): Promise<number> => {
			const parts = label
				.split('›')
				.map((p) => p.trim())
				.filter(Boolean);
			const wanted = key(parts.join(PATH));
			const cached = known.get(wanted);
			if (cached != null) return cached;
			const index = indexLocations(locs);
			let matches = locs.filter((l) => key(locationPath(l.id, index)!) === wanted);
			if (!matches.length && parts.length === 1)
				matches = locs.filter((l) => key(l.name) === wanted);
			if (matches.length > 1) ambiguous.add(label.trim());
			let id = (matches.find((l) => l.eventId === eventId) ?? matches[0])?.id;
			if (id == null) {
				const name = parts.at(-1) ?? label.trim();
				const parentId = parts.length > 1 ? await locationId(parts.slice(0, -1).join(PATH)) : null;
				[{ id }] = await tx
					.insert(locations)
					.values({ eventId, name, parentId })
					.returning({ id: locations.id });
				locs.push({ id, eventId, name, parentId, lat: null, lng: null });
				summary.newLocations++;
			}
			known.set(wanted, id);
			return id;
		};

		// Wie E-Mail und Koordinaten: schon Eingetragenes bleibt.
		const hasPresence = new Set(
			existingPeople.filter((p) => p.presences[eventId]?.length).map((p) => p.id)
		);
		for (const p of payload.people) {
			const id = await personId(p.name, p.email);
			if (!p.presence || hasPresence.has(id)) continue;
			const presences = presencesFromText(p.presence);
			if (!presences)
				error(
					400,
					`Nichts importiert: Die Anwesenheit von „${p.name}“ ist nicht lesbar („${p.presence}“). Erwartet wird z. B. „2026-03-13 14:00 bis 2026-03-15“.`
				);
			await setPresences([id], eventId, presences, tx);
		}
		// Erst einfache Namen samt „Übergeordnet“, dann Pfade - die finden so die schon verschachtelten Orte.
		const isPath = (l: { name: string }) => l.name.includes('›');
		const simple = payload.locations.filter((l) => !isPath(l));
		for (const l of simple) await locationId(l.name);
		// „Übergeordnet“: nur Orte ohne Eltern-Ort bekommen einen, und nur ohne Zyklus.
		for (const l of simple) {
			if (!l.parent) continue;
			const loc = locs.find((x) => x.id === known.get(key(l.name)))!;
			// Geteilte Orte anderer Veranstaltungen ändert ein Import nicht
			if (loc.parentId != null || loc.eventId !== eventId) continue;
			const parentId = await locationId(l.parent);
			if (ancestry(parentId, indexLocations(locs)).some((x) => x.id === loc.id)) continue;
			loc.parentId = parentId;
			await tx.update(locations).set({ parentId }).where(eq(locations.id, loc.id));
		}
		for (const l of payload.locations) {
			const id = await locationId(l.name);
			const loc = locs.find((x) => x.id === id)!;
			if (l.lat == null || l.lng == null || loc.lat != null || loc.eventId !== eventId) continue;
			Object.assign(loc, { lat: l.lat, lng: l.lng });
			await tx.update(locations).set({ lat: l.lat, lng: l.lng }).where(eq(locations.id, id));
		}

		const groupIds = new Map((await listGroups(eventId, tx)).map((g) => [key(g.name), g.id]));
		for (const g of payload.groups) {
			let id = groupIds.get(key(g.name));
			if (id == null) {
				[{ id }] = await tx
					.insert(groups)
					.values({ eventId, name: g.name.trim() })
					.returning({ id: groups.id });
				groupIds.set(key(g.name), id);
				summary.newGroups++;
			}
			for (const name of g.people) {
				await tx
					.insert(groupMembers)
					.values({ groupId: id, personId: await personId(name) })
					.onConflictDoNothing();
			}
		}

		const vehicleIds = new Map(
			(
				await tx
					.select({ id: vehicles.id, name: vehicles.name })
					.from(vehicles)
					.where(eq(vehicles.eventId, eventId))
			).map((v) => [key(v.name), v.id])
		);
		const unknownVehicles = new Set<string>();
		const existingDays = await listDays(eventId, tx);
		const replaced = new Set<number>();
		for (const day of payload.days) {
			// Der Tag selbst bleibt beim Ersetzen bestehen: an ihm hängen Planungsmodus, Startorte der
			// Personen und der zuletzt gesendete Stand für „Nur Änderungen“.
			const same = payload.replaceExistingDays
				? existingDays.filter((d) => key(d.label) === key(day.label) && !replaced.has(d.id))
				: [];
			const [kept, ...duplicates] = same;
			for (const d of duplicates) await tx.delete(scheduleDays).where(eq(scheduleDays.id, d.id));
			same.forEach((d) => replaced.add(d.id));
			summary.replacedDays += same.length;
			if (kept) {
				await tx.delete(scheduleItems).where(eq(scheduleItems.dayId, kept.id));
				if (day.date)
					await tx.update(scheduleDays).set({ date: day.date }).where(eq(scheduleDays.id, kept.id));
				if (duplicates.some((d) => d.planning))
					await tx.update(scheduleDays).set({ planning: true }).where(eq(scheduleDays.id, kept.id));
			}
			const created = kept ?? (await createDay(eventId, day.label, day.date, tx));
			summary.days++;

			for (const [i, item] of day.items.entries()) {
				const to = item.location ? await locationId(item.location) : null;
				const from = item.from ? await locationId(item.from) : null;
				if (from != null && (to == null || from === to))
					error(
						400,
						`Nichts importiert: „${item.title}“ (${day.label}) hat einen Start, aber ${to == null ? 'keinen Ort als Ziel' : 'Start und Ziel sind gleich'}.`
					);
				const vehicleId = item.vehicle ? vehicleIds.get(key(item.vehicle)) : null;
				if (from != null && vehicleId === undefined) unknownVehicles.add(item.vehicle!.trim());
				const itemId = await createItem(
					created,
					{
						time: parseTimeOrNull(item.time),
						endTime: parseTimeOrNull(item.endTime),
						timeNote: item.timeNote,
						title: from == null ? plainTitle(item.title) : item.title,
						info: from == null && item.title.startsWith('*'),
						chore: from == null && item.title.startsWith('#'),
						locationId: to,
						fromLocationId: from,
						vehicleId,
						shuttleDetail: SHUTTLE_DETAILS.find((d) => d.id === item.shuttleDetail)?.id,
						teamInfo: item.teamInfo,
						needed: item.needed
					},
					tx,
					i
				);
				summary.items++;
				for (const name of item.people) {
					await tx
						.insert(scheduleAssignments)
						.values({
							itemId,
							personId: await personId(name),
							driver: from != null && Boolean(item.drivers?.includes(name)),
							responsible: from == null && Boolean(item.responsible?.includes(name))
						})
						.onConflictDoNothing();
				}
			}
		}
		summary.ambiguousLocations = [...ambiguous];
		summary.unknownVehicles = [...unknownVehicles];
	});
	return { summary };
}

// Was beim Ersetzen vorhandener Tage unwiderruflich verloren ginge.
async function importLosses(eventId: number, payload: ImportPayload): Promise<string[]> {
	const days = await listDays(eventId);
	const items = await listItems(days.map((d) => d.id));
	const trips = items.filter(isShuttle);
	const messages = trips.length
		? await db
				.select({ itemId: shuttleMessages.itemId })
				.from(shuttleMessages)
				.where(
					inArray(
						shuttleMessages.itemId,
						trips.map((t) => t.id)
					)
				)
		: [];
	const messaged = new Set(messages.map((m) => m.itemId));
	return payload.days.flatMap((day) => {
		const ids = new Set(days.filter((d) => key(d.label) === key(day.label)).map((d) => d.id));
		const old = trips.filter((t) => ids.has(t.dayId));
		const running = old.filter(
			(t) =>
				t.departedAt ||
				t.arrivedAt ||
				t.delayMinutes ||
				t.missedIds.length ||
				t.addedIds.length ||
				messaged.has(t.id)
		);
		const driven = old.filter((t) => t.vehicleId != null).length;
		const split = old.filter((t) => t.splitId != null).length;
		const staffed = items.filter((i) => ids.has(i.dayId) && i.needed != null).length;
		// Über den Titel: Umbenanntes zählt als fehlend, Doppeltes so oft, wie es vorkommt.
		const left = payload.days
			.filter((d) => key(d.label) === key(day.label))
			.flatMap((d) => d.items.map((i) => key(i.from ? i.title : plainTitle(i.title))));
		const missing = items.filter((i) => {
			if (!ids.has(i.dayId)) return false;
			const at = left.indexOf(key(i.title));
			if (at >= 0) left.splice(at, 1);
			return at < 0;
		}).length;
		return [
			...(missing
				? [
						`${day.label}: ${count(missing, 'Programmpunkt steht nicht in der Tabelle und fällt', 'Programmpunkte stehen nicht in der Tabelle und fallen')} weg.`
					]
				: []),
			...(staffed && !day.hasNeeded
				? [
						`${day.label}: Bei ${count(staffed, 'Programmpunkt', 'Programmpunkten')} geht verloren, wie viele Personen nötig sind, weil die Spalte „Benötigt“ fehlt.`
					]
				: []),
			...(driven && day.hasFrom && !day.hasVehicle
				? [
						`${day.label}: ${count(driven, 'Fahrt verliert', 'Fahrten verlieren')} ihr Fahrzeug, weil die Spalte „Fahrzeug“ fehlt.`
					]
				: []),
			...(split && day.hasFrom
				? [
						`${day.label}: ${split === 1 ? '1 aufgeteilte Fahrt ist' : `${split} aufgeteilte Fahrten sind`} danach nicht mehr mit den anderen Teilfahrten verbunden.`
					]
				: []),
			...(old.length && !day.hasFrom
				? [
						`${day.label}: ${old.length === 1 ? '1 Fahrt wird zu einem normalen Programmpunkt' : `${old.length} Fahrten werden zu normalen Programmpunkten`}, weil die Spalte „Start“ fehlt.`
					]
				: []),
			...(running.length
				? [
						`${day.label}: Bei ${count(running.length, 'Fahrt', 'Fahrten')} gehen Status (losgefahren, angekommen, Verspätung, wer gefehlt hat) und verschickte Slack-Nachrichten verloren.`
					]
				: [])
		];
	});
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
	// Excel verbietet auch Apostrophe am Rand und den Namen „History“.
	const clean = name
		.replace(/[[\]:*?/\\]/g, ' ')
		.slice(0, 31)
		.replace(/^[\s']+|[\s']+$/g, '');
	const base = /^history$/i.test(clean) ? `${clean} (1)` : clean || 'Tag';
	let candidate = base;
	for (let n = 2; used.has(candidate.toLowerCase()); n++) candidate = `${base.slice(0, 27)} (${n})`;
	used.add(candidate.toLowerCase());
	return candidate;
}

const SHEET_MIME = 'application/vnd.google-apps.spreadsheet';

// Export in ein vorhandenes Google Sheet. Ohne confirmed nur nachsehen, was ersetzt würde. Der Inhalt
// wird als .xlsx hochgeladen; Google wandelt ihn um und behält Link, Freigaben und Versionsverlauf.
export async function exportToGoogle(
	eventId: number,
	link: string,
	confirmed: boolean
): Promise<{ name: string; isPublic: boolean; written: boolean }> {
	const id = sheetId(link);
	const account = googleServiceAccount();
	if (!account)
		throw new Error(
			'Für den Export nach Google Sheets fehlt der Service-Account (GOOGLEAUTH_EMAIL und GOOGLEAUTH_SECRET).'
		);
	const headers = {
		authorization: `Bearer ${await googleAccessToken(account, 'https://www.googleapis.com/auth/drive')}`
	};

	const res = await fetch(
		`https://www.googleapis.com/drive/v3/files/${id}?supportsAllDrives=true&fields=name,mimeType,capabilities(canEdit),permissions(type)`,
		{ headers }
	);
	if (res.status === 404)
		throw new Error(
			`Das Sheet wurde nicht gefunden. Bitte für ${account} mit Bearbeitungszugriff freigeben.`
		);
	if (!res.ok) throw new Error(`Google lehnt den Zugriff ab: ${await googleError(res)}`);
	const file = (await res.json()) as {
		name: string;
		mimeType: string;
		capabilities?: { canEdit?: boolean };
		permissions?: { type: string }[];
	};
	if (file.mimeType !== SHEET_MIME)
		throw new Error(
			'Der Link zeigt nicht auf ein Google Sheet (hochgeladene Excel-Dateien bitte erst in Google Sheets umwandeln).'
		);
	if (!file.capabilities?.canEdit)
		throw new Error(
			`Das Sheet „${file.name}“ ist nur zum Lesen freigegeben. Bitte für ${account} mit Bearbeitungszugriff freigeben.`
		);
	const info = {
		name: file.name,
		isPublic: (file.permissions ?? []).some((p) => p.type === 'anyone')
	};
	if (!confirmed) return { ...info, written: false };

	const boundary = `masterplan-${randomUUID()}`;
	const body = new Blob([
		`--${boundary}\r\nContent-Type: application/json; charset=UTF-8\r\n\r\n${JSON.stringify({ mimeType: SHEET_MIME })}\r\n--${boundary}\r\nContent-Type: application/vnd.openxmlformats-officedocument.spreadsheetml.sheet\r\n\r\n`,
		await exportEvent(eventId),
		`\r\n--${boundary}--`
	]);
	const put = await fetch(
		`https://www.googleapis.com/upload/drive/v3/files/${id}?uploadType=multipart&supportsAllDrives=true&fields=id,mimeType`,
		{
			method: 'PATCH',
			headers: { ...headers, 'content-type': `multipart/related; boundary=${boundary}` },
			body
		}
	);
	if (!put.ok) throw new Error(`Google hat den Export abgelehnt: ${await googleError(put)}`);
	return { ...info, written: true };
}

async function googleError(res: Response): Promise<string> {
	const data = (await res.json().catch(() => null)) as { error?: { message?: string } } | null;
	return data?.error?.message ?? `Fehler ${res.status}`;
}

function styleHeader(ws: ExcelJS.Worksheet) {
	ws.getRow(1).font = { bold: true };
	ws.views = [{ state: 'frozen', ySplit: 1 }];
}

export async function exportEvent(eventId: number): Promise<ArrayBuffer> {
	const [persons, locationList, groupList, days] = await Promise.all([
		listPeople(eventId),
		listLocations(eventId),
		listGroups(eventId),
		listDays(eventId)
	]);
	// Zeilen in der Reihenfolge der importierten Tabelle, nicht nach Uhrzeit
	const items = (await listItems(days.map((d) => d.id))).sort(
		(a, b) => a.sortOrder - b.sortOrder || a.id - b.id
	);
	const peopleById = new Map(persons.map((p) => [p.id, p.name]));
	const workbook = new ExcelJS.Workbook();
	const used = new Set<string>(['personen', 'orte', 'gruppen']);

	// Gleichnamige Orte mit ganzem Pfad, damit der Import sie auseinanderhält.
	const index = indexLocations(locationList);
	const nameCount = new Map<string, number>();
	for (const l of locationList) nameCount.set(key(l.name), (nameCount.get(key(l.name)) ?? 0) + 1);
	const place = (id: number | null) => {
		const loc = id == null ? undefined : index.get(id);
		return !loc ? '' : nameCount.get(key(loc.name))! > 1 ? locationPath(loc.id, index)! : loc.name;
	};

	for (const day of days) {
		const ws = workbook.addWorksheet(sheetName(day.label, used));
		// Blattnamen sind auf 31 Zeichen begrenzt; weicht er ab, steht der volle Name in einer eigenen Spalte.
		const longName = ws.name !== day.label;
		ws.addRow([
			'Datum',
			'Uhrzeit',
			'Bis',
			'Zeit-Hinweis',
			'Programmpunkt',
			'Start',
			'Ort',
			'Namen in Slack',
			'Fahrzeug',
			'Team Info',
			'Benötigt',
			...(longName ? ['Tagesname'] : []),
			...persons.map((p) => p.name)
		]);
		for (const item of items.filter((i) => i.dayId === day.id)) {
			const assigned = new Set(item.personIds);
			const drivers = new Set(isShuttle(item) ? item.driverIds : []);
			const leads = new Set(item.responsibleIds);
			ws.addRow([
				day.date ?? '',
				item.time ?? '',
				item.endTime ?? '',
				item.timeNote ?? '',
				`${item.info ? '*' : item.chore ? '#' : ''}${item.title}`,
				isShuttle(item) ? place(item.fromLocationId) : '',
				place(item.locationId),
				isShuttle(item) ? item.shuttleDetail : '',
				(isShuttle(item) && item.vehicle?.name) || '',
				item.teamInfo ? 1 : '',
				item.needed ?? '',
				...(longName ? [day.label] : []),
				...persons.map((p) =>
					drivers.has(p.id) ? 'F' : leads.has(p.id) ? 'V' : assigned.has(p.id) ? 1 : ''
				)
			]);
		}
		styleHeader(ws);
		ws.getColumn(5).width = 32;
		ws.getColumn(6).width = 20;
		ws.getColumn(7).width = 20;
	}

	const peopleSheet = workbook.addWorksheet('Personen');
	peopleSheet.addRow(['Name', 'E-Mail', 'Anwesenheit']);
	persons.forEach((p) => peopleSheet.addRow([p.name, p.email ?? '', presencesToText(p.presences)]));
	styleHeader(peopleSheet);

	const locationSheet = workbook.addWorksheet('Orte');
	locationSheet.addRow(['Name', 'Lat', 'Lng', 'Übergeordnet']);
	locationList.forEach((l) =>
		locationSheet.addRow([place(l.id), l.lat ?? '', l.lng ?? '', place(l.parentId)])
	);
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
