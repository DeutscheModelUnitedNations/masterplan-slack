// Anwesenheiten: beliebig viele Zeiträume je Person. Reine Funktionen, geprüft in scripts/check-presence.ts.
// Ohne Eintrag gilt eine Person als immer da. Zeiten sind Ortszeit der Veranstaltung, ohne Zeitzone.
import { formatDayShort, parseMinutes } from './utils/dates';

// "YYYY-MM-DD HH:MM"; ein ganzer letzter Tag endet um 00:00 des Folgetags.
export interface Presence {
	from: string;
	to: string;
}

// da, nur einen Teil der Zeit da, die ganze Zeit weg
export type Availability = 'here' | 'partly' | 'away';

const DAY = 1440;
const dayMinutes = (date: string) => Date.parse(`${date}T00:00:00Z`) / 60_000;
const absolute = (stamp: string) =>
	dayMinutes(stamp.slice(0, 10)) + (parseMinutes(stamp.slice(11)) ?? 0);

// Sortiert; was sich überschneidet oder nahtlos anschließt, ist ein Zeitraum.
function spans(presences: Presence[]): [number, number][] {
	const out: [number, number][] = [];
	for (const [a, b] of presences
		.map((p): [number, number] => [absolute(p.from), absolute(p.to)])
		.sort((x, y) => x[0] - y[0])) {
		const last = out.at(-1);
		if (last && a <= last[1]) last[1] = Math.max(last[1], b);
		else out.push([a, b]);
	}
	return out;
}

// Ist jemand bei einem Programmpunkt da? Ohne Datum lässt es sich nicht sagen (= da). Ohne Uhrzeit zählt
// nur, ob die Person an dem Tag überhaupt da ist; ohne Ende zählt der Beginn.
export function availability(
	presences: Presence[] | undefined,
	date: string | null,
	time: string | null,
	endTime: string | null
): Availability {
	if (!presences?.length || !date) return 'here';
	const day = dayMinutes(date);
	const start = parseMinutes(time);
	const overlap = (a: number, b: number) =>
		spans(presences).reduce((sum, [x, y]) => sum + Math.max(0, Math.min(b, y) - Math.max(a, x)), 0);
	if (start == null) return overlap(day, day + DAY) > 0 ? 'here' : 'away';
	const a = day + start;
	let end = parseMinutes(endTime) ?? start;
	if (end < start) end += DAY;
	if (end === start) return spans(presences).some(([x, y]) => x <= a && a <= y) ? 'here' : 'away';
	const covered = overlap(a, day + end);
	return covered === 0 ? 'away' : covered < end - start ? 'partly' : 'here';
}

export const presentOn = (presences: Presence[] | undefined, date: string | null) =>
	availability(presences, date, null, null) !== 'away';

// Zu einer Uhrzeit (Minuten seit Mitternacht) da?
export function presentAt(
	presences: Presence[] | undefined,
	date: string | null,
	minutes: number
): boolean {
	if (!presences?.length || !date) return true;
	const t = dayMinutes(date) + minutes;
	return spans(presences).some(([a, b]) => a <= t && t < b);
}

// Minuten seit Mitternacht, zu denen an diesem Tag jemand kommt oder geht.
export function presenceChanges(presences: Presence[], date: string | null): number[] {
	if (!date) return [];
	return spans(presences)
		.flat()
		.map((t) => t - dayMinutes(date))
		.filter((m) => m > 0 && m < DAY);
}

// Wann an diesem Tag da, in Minuten seit Mitternacht (0 bis 1440). Ohne Eintrag: der ganze Tag.
export function daySegments(presences: Presence[], date: string): [number, number][] {
	if (!presences.length) return [[0, DAY]];
	const day = dayMinutes(date);
	return spans(presences)
		.map(([a, b]): [number, number] => [Math.max(0, a - day), Math.min(DAY, b - day)])
		.filter(([a, b]) => b > a);
}

// ---- Eingabe: Datum und Uhrzeit getrennt, leere Uhrzeit = ganzer Tag -----------------

export interface PresenceRow {
	fromDate: string;
	fromTime: string;
	toDate: string;
	toTime: string;
}

const shift = (date: string, days: number) =>
	new Date((dayMinutes(date) + days * DAY) * 60_000).toISOString().slice(0, 10);

export function toRow({ from, to }: Presence): PresenceRow {
	const wholeDay = to.endsWith(' 00:00');
	return {
		fromDate: from.slice(0, 10),
		fromTime: from.endsWith(' 00:00') ? '' : from.slice(11),
		toDate: wholeDay ? shift(to.slice(0, 10), -1) : to.slice(0, 10),
		toTime: wholeDay ? '' : to.slice(11)
	};
}

export const fromRow = (r: PresenceRow): Presence => ({
	from: `${r.fromDate} ${r.fromTime || '00:00'}`,
	to: r.toTime ? `${r.toDate} ${r.toTime}` : `${r.toDate ? shift(r.toDate, 1) : ''} 00:00`
});

// Was an einer Zeile fehlt, sonst ''.
export function rowError(r: PresenceRow): string {
	if (!r.fromDate || !r.toDate) return 'Bitte beide Daten angeben.';
	const p = fromRow(r);
	return p.to > p.from ? '' : 'Das Ende muss nach dem Beginn liegen.';
}

// "Fr, 13.03. 14:00 bis So, 15.03."
export function presenceLabel(p: Presence): string {
	const r = toRow(p);
	const end = (date: string, time: string) => `${formatDayShort(date)}${time ? ` ${time}` : ''}`;
	if (r.fromDate === r.toDate)
		return r.fromTime || r.toTime
			? `${end(r.fromDate, r.fromTime || '00:00')} bis ${r.toTime || '24:00'}`
			: end(r.fromDate, '');
	return `${end(r.fromDate, r.fromTime)} bis ${end(r.toDate, r.toTime)}`;
}
export const presencesLabel = (list: Presence[]) => list.map(presenceLabel).join(', ');

// ---- Prüfen und Tabelle ----------------------------------------------------------------

const STAMP = /^(\d{4}-\d{2}-\d{2}) ([01]\d|2[0-3]):[0-5]\d$/;
const realDate = (date: string) => !Number.isNaN(dayMinutes(date)) && shift(date, 0) === date;

// Unbekannte Eingabe in geprüfte, sortierte Zeiträume; null = ungültig.
export function readPresences(value: unknown): Presence[] | null {
	if (!Array.isArray(value) || value.length > 50) return null;
	const out: Presence[] = [];
	for (const p of value as Partial<Presence>[]) {
		const ok = [p?.from, p?.to].every(
			(s) => typeof s === 'string' && STAMP.test(s) && realDate(s.slice(0, 10))
		);
		if (!ok || p.to! <= p.from!) return null;
		out.push({ from: p.from!, to: p.to! });
	}
	return out.sort((a, b) => a.from.localeCompare(b.from) || a.to.localeCompare(b.to));
}

// Tabellenspalte „Anwesenheit“: "2026-03-13 14:00 bis 2026-03-15; 2026-03-17 bis 2026-03-18 12:00"
export const presencesToText = (list: Presence[]) =>
	list
		.map(toRow)
		.map((r) => `${`${r.fromDate} ${r.fromTime}`.trim()} bis ${`${r.toDate} ${r.toTime}`.trim()}`)
		.join('; ');

// Auch deutsche Daten (13.03.2026). null = nicht lesbar.
export function presencesFromText(text: string): Presence[] | null {
	const end = (s: string) => {
		const m =
			/^(?:(\d{4})-(\d{2})-(\d{2})|(\d{1,2})\.(\d{1,2})\.(\d{4}))(?:[ ,]+(\d{1,2}):(\d{2}))?$/.exec(
				s.trim()
			);
		if (!m) return null;
		const date = m[1]
			? `${m[1]}-${m[2]}-${m[3]}`
			: `${m[6]}-${m[5].padStart(2, '0')}-${m[4].padStart(2, '0')}`;
		return realDate(date) ? { date, time: m[7] ? `${m[7].padStart(2, '0')}:${m[8]}` : '' } : null;
	};
	const rows: Presence[] = [];
	for (const part of text.split(/[;\n]/).filter((s) => s.trim())) {
		const [a, b, ...rest] = part.split(/\s+bis\s+|\s*–\s*|\s+-\s+/).map(end);
		if (!a || b === null || rest.length) return null;
		const to = b ?? a;
		rows.push(
			fromRow({ fromDate: a.date, fromTime: a.time, toDate: to.date, toTime: b ? b.time : '' })
		);
	}
	return readPresences(rows);
}
