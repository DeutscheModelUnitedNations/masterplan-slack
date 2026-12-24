// Tabellen-Import: erkennt im Format der bisherigen Google-Sheets-Masterplaene
// (ein Blatt pro Tag, erst Kopfspalten wie Uhrzeit/Programmpunkt/Ort, danach
// eine Spalte pro Person mit "1") die Spalten und baut daraus ein ImportPayload.
// Laeuft im Browser, damit die Zuordnung vor dem Speichern angepasst werden kann;
// der Server liefert nur die rohen Zellen (siehe src/api/services/spreadsheet.ts).

export interface RawSheet {
	name: string;
	rows: string[][];
}

export type SheetRole = 'day' | 'groups' | 'locations' | 'people' | 'ignore';

export const HEAD_FIELDS = [
	'time',
	'endTime',
	'timeNote',
	'title',
	'from',
	'location',
	'shuttleDetail',
	'vehicle',
	'teamInfo',
	'needed',
	'date',
	'dayLabel',
	'group'
] as const;
export type HeadField = (typeof HEAD_FIELDS)[number];

export const HEAD_FIELD_LABELS: Record<HeadField, string> = {
	time: 'Uhrzeit',
	endTime: 'Bis',
	timeNote: 'Zeit-Hinweis',
	title: 'Programmpunkt',
	from: 'Start (Fahrt)',
	location: 'Ort',
	shuttleDetail: 'Namen in Slack',
	vehicle: 'Fahrzeug',
	teamInfo: 'Team-Info',
	needed: 'Benötigte Personen',
	date: 'Datum',
	dayLabel: 'Tagesname',
	group: 'Gruppen'
};

export interface DaySheetMapping {
	headerRow: number;
	columns: Record<HeadField, number | null>;
	firstPersonCol: number | null;
	label: string;
	date: string; // '' = kein Datum
}

export interface ImportItem {
	// "HH:MM" oder null; nicht erkannte Zeitangaben ("danach", "open end") landen in timeNote
	time: string | null;
	endTime: string | null;
	timeNote: string | null;
	title: string;
	// Gesetzt = Fahrt von hier nach location. Orte als Name oder Pfad („Landtag › Plenarsaal“).
	from: string | null;
	location: string | null;
	shuttleDetail: string | null;
	// Name eines Fahrzeugs der Veranstaltung, nur bei Fahrten
	vehicle?: string | null;
	teamInfo: boolean;
	// Mindestbesetzung
	needed?: number | null;
	people: string[];
	// Teil von people; in der Tabelle „F“ statt „1“
	drivers: string[];
	// Teil von people, nur ohne Start; in der Tabelle „V“ statt „1“
	responsible?: string[];
}

export interface ImportDay {
	label: string;
	date: string | null;
	// Gibt es die Spalte „Start“? Ohne sie würden Fahrten beim Ersetzen zu normalen Programmpunkten.
	hasFrom: boolean;
	// Ebenso „Fahrzeug“
	hasVehicle?: boolean;
	// Ebenso „Benötigt“
	hasNeeded?: boolean;
	items: ImportItem[];
}

export interface ImportPayload {
	days: ImportDay[];
	groups: { name: string; people: string[] }[];
	// parent: Name des übergeordneten Orts (Spalte „Übergeordnet“), optional
	locations: { name: string; lat: number | null; lng: number | null; parent?: string | null }[];
	// presence: Text aus der Spalte „Anwesenheit“, gelesen wird er beim Speichern
	people: { name: string; email: string | null; presence?: string | null }[];
	// Bereits vorhandene Tage mit gleichem Namen vorher loeschen - macht einen
	// erneuten Import derselben Tabelle wiederholbar statt doppelt.
	replaceExistingDays: boolean;
	// Verluste beim Ersetzen (siehe ImportResult) sind bestätigt
	confirmed?: boolean;
}

// losses: nichts gespeichert, erst bestätigen lassen
export type ImportResult = { losses: string[] } | { summary: ImportSummary };

export interface ImportSummary {
	days: number;
	replacedDays: number;
	items: number;
	newPeople: number;
	newLocations: number;
	newGroups: number;
	// Ortsnamen, die es mehrfach gibt und die deshalb nicht eindeutig zuzuordnen waren
	ambiguousLocations: string[];
	// Fahrzeuge aus der Tabelle, die es in der Veranstaltung nicht gibt
	unknownVehicles: string[];
}

// ---- Erkennung -------------------------------------------------------------

function norm(s: string): string {
	return s
		.toLowerCase()
		.normalize('NFD')
		.replace(/[̀-ͯ]/g, '')
		.replace(/[^a-z0-9]+/g, ' ')
		.trim();
}

const HEADER_PATTERNS: Record<HeadField, RegExp> = {
	time: /^(uhrzeit|zeit|von|beginn|start|time|wann)$/,
	endTime: /^(bis|ende|end|end time|endzeit)$/,
	timeNote: /^(zeit ?hinweis|zeit ?notiz)$/,
	title:
		/^(programmpunkt|programm|was|titel|title|aktivitat|beschreibung|event|punkt|termin|task|aufgabe)$/,
	// „Startort“ hieß die Spalte bis 2026. „Start“ ohne Uhrzeit-Spalte davor ist die Uhrzeit (time steht zuerst).
	from: /^(start|startort|start ort|von ort|abfahrtsort)$/,
	location: /^(ort|location|raum|wo|venue)$/,
	// „Fahrt-Details“ hieß die Spalte bis 2026
	shuttleDetail: /^(namen in slack|fahrt ?details?)$/,
	vehicle: /^(fahrzeug|vehicle)$/,
	teamInfo: /^(team ?info|teammitglieder)$/,
	needed: /^(benotigt|benotigte personen|mindestbesetzung)$/,
	date: /^(datum|date|tag)$/,
	dayLabel: /^tagesname$/,
	group: /^(mapping|mapp|groups?|gruppen?)\d*( |$)/
};

// Spalten, die zwischen den Personen stehen koennen, aber keine Person sind -
// dieselben Woerter hat schon das alte R-Tool ignoriert. Nur ganze Woerter: „Sümeyye“ ist eine Person.
const NON_PERSON_PREFIX = /^(mapping|mapp|groups?|gruppen?|summen?|sum)\d*( |$)/;

export function guessRole(name: string): SheetRole {
	const n = norm(name);
	if (/^(mapp|grupp|group)/.test(n)) return 'groups';
	if (/^(orte?|locations?|raume?)$/.test(n)) return 'locations';
	if (/^(personen|people|teilnehmende|team)$/.test(n)) return 'people';
	return 'day';
}

export function guessHeaderRow(rows: string[][]): number {
	const idx = rows.findIndex((r) => r.filter((c) => c.trim()).length >= 2);
	return Math.max(0, idx);
}

export function guessDayMapping(
	sheet: RawSheet,
	headerRow = guessHeaderRow(sheet.rows)
): DaySheetMapping {
	const header = sheet.rows[headerRow] ?? [];
	const columns = Object.fromEntries(HEAD_FIELDS.map((f) => [f, null])) as Record<
		HeadField,
		number | null
	>;
	header.forEach((cell, i) => {
		const n = norm(cell);
		if (!n) return;
		for (const field of HEAD_FIELDS) {
			if (columns[field] == null && HEADER_PATTERNS[field].test(n)) {
				columns[field] = i;
				return;
			}
		}
	});
	// „bis“ ohne Beginn: die unbeschriftete Spalte direkt davor ist die Uhrzeit (Blatt mit leerer Ecke).
	if (columns.time == null && columns.endTime != null && columns.endTime > 0)
		if (!header[columns.endTime - 1]?.trim()) columns.time = columns.endTime - 1;
	// Ohne erkannten Titel: erste Text-Spalte nach der Uhrzeit nehmen.
	if (columns.title == null) {
		const taken = new Set(Object.values(columns).filter((c) => c != null));
		const candidate = header.findIndex((c, i) => c.trim() && !taken.has(i));
		columns.title = candidate >= 0 ? candidate : null;
	}

	// Personen beginnen direkt nach der letzten erkannten Kopfspalte.
	// Die Gruppen-Spalte zählt nicht: Sie steht oft hinter oder zwischen den Personen und wird dort übersprungen.
	const { group: _group, ...head } = columns;
	const lastHead = Math.max(-1, ...Object.values(head).filter((c): c is number => c != null));
	let firstPersonCol: number | null = null;
	for (let i = lastHead + 1; i < header.length; i++) {
		const n = norm(header[i]);
		if (n && !NON_PERSON_PREFIX.test(n)) {
			firstPersonCol = i;
			break;
		}
	}

	return {
		headerRow,
		columns,
		firstPersonCol,
		label:
			(columns.dayLabel != null &&
				sheet.rows
					.slice(headerRow + 1)
					.map((r) => (r[columns.dayLabel!] ?? '').trim())
					.find(Boolean)) ||
			sheet.name,
		date: parseDate(sheet.name) ?? firstDateInColumn(sheet, headerRow, columns.date) ?? ''
	};
}

function firstDateInColumn(sheet: RawSheet, headerRow: number, col: number | null): string | null {
	if (col == null) return null;
	for (const row of sheet.rows.slice(headerRow + 1)) {
		const d = parseDate(row[col] ?? '');
		if (d) return d;
	}
	return null;
}

// ---- Werte parsen ----------------------------------------------------------

// "2026-03-12", "12.03.2026", "12.03.26", "Mi 12.03." (ohne Jahr -> aktuelles Jahr)
export function parseDate(raw: string): string | null {
	const iso = /(\d{4})-(\d{2})-(\d{2})/.exec(raw);
	if (iso) return realDate(Number(iso[1]), Number(iso[2]), Number(iso[3]));
	const de = /(\d{1,2})\.(\d{1,2})\.(\d{2,4})?/.exec(raw);
	if (!de) return null;
	const d = Number(de[1]);
	const m = Number(de[2]);
	let y = de[3] ? Number(de[3]) : new Date().getFullYear();
	if (y < 100) y += 2000;
	return realDate(y, m, d);
}

// null, wenn es den Tag nicht gibt (31.02.)
function realDate(y: number, m: number, d: number): string | null {
	const iso = `${y}-${String(m).padStart(2, '0')}-${String(d).padStart(2, '0')}`;
	const date = new Date(`${iso}T00:00:00Z`);
	return !Number.isNaN(+date) && date.toISOString().startsWith(iso) ? iso : null;
}

// „24:00“ bleibt hier stehen: als Ende heißt es Mitternacht, als Beginn ist es keine Uhrzeit.
function hhmm(h: number, m: number): string | null {
	if (h > 24 || (h === 24 && m > 0) || m > 59) return null;
	return `${String(h).padStart(2, '0')}:${String(m).padStart(2, '0')}`;
}

// "09:00", "9.00 Uhr", "15,45", "09:00 - 10:30", "9-10 Uhr", 0.375 (Tagesbruchteil).
// "-", "–", "." heißen "keine Zeit"; anderer Text ("danach", "open end") wird zum Hinweis.
export function parseTimeRange(raw: string): {
	time: string | null;
	endTime: string | null;
	note: string | null;
} {
	const s = raw.trim().replace(/^\d{4}-\d{2}-\d{2}\s*/, '');
	if (!s || /^[-–.]+$/.test(s)) return { time: null, endTime: null, note: null };

	const num = Number(s);
	// „00.30“ und „0.30“ sind Uhrzeiten: Eine Zahl aus einer Zelle hat keine Null vorn oder hinten.
	if (!Number.isNaN(num) && num > 0 && num < 1 && !/^00|0$/.test(s)) {
		const total = Math.round(num * 24 * 60);
		const time = hhmm(Math.floor(total / 60), total % 60);
		return time ? { time, endTime: null, note: null } : { time: null, endTime: null, note: s };
	}

	// „15,30“ als Zahl eingetippt kommt als 15.3 an
	const typed = /^(\d{1,2})[.,](\d)$/.exec(s);
	if (typed) {
		const time = hhmm(Number(typed[1]), Number(typed[2]) * 10);
		return time ? { time, endTime: null, note: null } : { time: null, endTime: null, note: s };
	}

	const times = [...s.matchAll(/(\d{1,2})[:.,](\d{2})(?!\d)/g)].map((m) =>
		hhmm(Number(m[1]), Number(m[2]))
	);
	// Eine ungültige Angabe ("22:00 - 24:30") bleibt als Hinweis stehen, statt still zu verschwinden.
	if (times.length > 0)
		return {
			time: times[0],
			endTime: times[1] ?? null,
			note: times.slice(0, 2).includes(null) ? s : null
		};

	const hours = /^(\d{1,2})\s*(?:uhr)?\s*(?:(?:-|–|bis)\s*(\d{1,2})\s*(?:uhr)?)?$/i.exec(s);
	const start = hours && hhmm(Number(hours[1]), 0);
	if (start)
		return { time: start, endTime: hours[2] ? hhmm(Number(hours[2]), 0) : null, note: null };
	// Nicht erkannt: als Hinweis behalten, der Kalender zeigt den Punkt dann "ohne Zeit".
	return { time: null, endTime: null, note: s };
}

export function isAssigned(raw: string): boolean {
	const s = raw.trim().toLowerCase();
	if (!s) return false;
	if (/^(x|ja|yes|true|wahr|✓|✔)$/.test(s)) return true;
	const n = Number(s.replace(',', '.'));
	return !Number.isNaN(n) && n > 0;
}

// „F“ = fährt; gilt nur in Zeilen mit Start.
const isDriver = (raw: string) => /^(f|fahrer|fahrerin|fahrer[:*]in)$/i.test(raw.trim());
// „V“ = verantwortlich; gilt nur in Zeilen ohne Start.
const isLead = (raw: string) => /^(v|verantwortlich)$/i.test(raw.trim());

// Was keine Zahl von 1 bis 999 ist, heißt: egal wie viele.
function headcount(raw: string): number | null {
	const n = Number(raw);
	return Number.isInteger(n) && n >= 1 && n <= 999 ? n : null;
}

function splitList(raw: string): string[] {
	return raw
		.split(/[;\n]/)
		.map((s) => s.trim())
		.filter(Boolean);
}

function emptyish(raw: string | undefined): boolean {
	const s = (raw ?? '').trim();
	return !s || s === '-' || s === '–';
}

// ---- Blaetter -> Payload ---------------------------------------------------

export function personColumns(
	sheet: RawSheet,
	mapping: DaySheetMapping
): { col: number; name: string }[] {
	if (mapping.firstPersonCol == null) return [];
	const header = sheet.rows[mapping.headerRow] ?? [];
	const result: { col: number; name: string }[] = [];
	for (let i = mapping.firstPersonCol; i < header.length; i++) {
		const name = header[i].trim();
		if (name && !NON_PERSON_PREFIX.test(norm(name))) result.push({ col: i, name });
	}
	return result;
}

export function parseGroupsSheet(sheet: RawSheet): { name: string; people: string[] }[] {
	const headerRow = guessHeaderRow(sheet.rows);
	return sheet.rows
		.slice(headerRow + 1)
		.filter((r) => (r[0] ?? '').trim())
		.map((r) => ({ name: r[0].trim(), people: splitList(r[1] ?? '') }));
}

export function parseLocationsSheet(sheet: RawSheet): ImportPayload['locations'] {
	const headerRow = guessHeaderRow(sheet.rows);
	const coord = (v: string | undefined) => {
		const n = Number((v ?? '').trim().replace(',', '.'));
		return v?.trim() && !Number.isNaN(n) ? n : null;
	};
	return sheet.rows
		.slice(headerRow + 1)
		.filter((r) => (r[0] ?? '').trim())
		.map((r) => ({
			name: r[0].trim(),
			lat: coord(r[1]),
			lng: coord(r[2]),
			parent: (r[3] ?? '').trim() || null
		}));
}

export function parsePeopleSheet(sheet: RawSheet): ImportPayload['people'] {
	const headerRow = guessHeaderRow(sheet.rows);
	const presenceCol = (sheet.rows[headerRow] ?? []).findIndex((c) => /^anwesen/.test(norm(c)));
	return sheet.rows
		.slice(headerRow + 1)
		.filter((r) => (r[0] ?? '').trim())
		.map((r) => ({
			name: r[0].trim(),
			email: (r[1] ?? '').trim().toLowerCase() || null,
			presence: (r[presenceCol] ?? '').trim() || null
		}));
}

export function parseDaySheet(
	sheet: RawSheet,
	mapping: DaySheetMapping,
	groups: { name: string; people: string[] }[]
): { day: ImportDay; skippedRows: number; unknownColumns: string[] } {
	const { columns } = mapping;
	const persons = personColumns(sheet, mapping);
	const groupsByName = new Map(groups.map((g) => [norm(g.name), g.people]));
	const cell = (row: string[], col: number | null) => (col == null ? '' : (row[col] ?? '').trim());

	// Beschriftete Spalten, mit denen der Import nichts anfängt
	const known = new Set([...Object.values(columns), ...persons.map((p) => p.col)]);
	const unknownColumns = (sheet.rows[mapping.headerRow] ?? [])
		.map((c) => c.trim())
		.filter((c, i) => c && !known.has(i) && !NON_PERSON_PREFIX.test(norm(c)));

	const items: ImportItem[] = [];
	let skippedRows = 0;
	for (const row of sheet.rows.slice(mapping.headerRow + 1)) {
		if (row.every((c) => !c.trim())) continue;
		const title = cell(row, columns.title);
		if (!title) {
			skippedRows++;
			continue;
		}

		const range = parseTimeRange(cell(row, columns.time));
		const endRaw = cell(row, columns.endTime);
		const end = endRaw ? parseTimeRange(endRaw) : { time: range.endTime, note: null };
		const lateStart = range.time === '24:00';
		const timeNote =
			[range.note, lateStart ? '24:00' : null, end.note, cell(row, columns.timeNote)]
				.filter(Boolean)
				.join(' · ') || null;

		const from = emptyish(cell(row, columns.from)) ? null : cell(row, columns.from);
		const drivers = from
			? persons.filter((p) => isDriver(row[p.col] ?? '')).map((p) => p.name)
			: [];
		const responsible = from
			? []
			: persons.filter((p) => isLead(row[p.col] ?? '')).map((p) => p.name);
		const people = new Set([
			...drivers,
			...responsible,
			...persons.filter((p) => isAssigned(row[p.col] ?? '')).map((p) => p.name)
		]);
		// Gruppen-Mapping-Spalte wie im alten Tool: "Vorstand;Presse" oder "Alle".
		for (const g of splitList(cell(row, columns.group))) {
			if (norm(g) === 'alle') persons.forEach((p) => people.add(p.name));
			else groupsByName.get(norm(g))?.forEach((name) => people.add(name));
		}

		items.push({
			time: lateStart ? null : range.time,
			endTime: end.time === '24:00' ? '00:00' : end.time,
			timeNote,
			title,
			from,
			shuttleDetail: cell(row, columns.shuttleDetail) || null,
			vehicle: (from && cell(row, columns.vehicle)) || null,
			location: emptyish(cell(row, columns.location)) ? null : cell(row, columns.location),
			teamInfo: isAssigned(cell(row, columns.teamInfo)),
			needed: headcount(cell(row, columns.needed)),
			people: [...people],
			drivers,
			responsible
		});
	}

	return {
		day: {
			label: mapping.label.trim() || sheet.name,
			date: mapping.date || null,
			hasFrom: columns.from != null,
			hasVehicle: columns.vehicle != null,
			hasNeeded: columns.needed != null,
			items
		},
		skippedRows,
		unknownColumns
	};
}
