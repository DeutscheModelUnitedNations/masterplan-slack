// Rechnen für den Kalender im Ablaufplan: Raster, Ziehen, Farben und gemeinsame freie Zeit.
// Zeiten in Minuten seit Mitternacht. Reine Funktionen, geprüft von scripts/check-day-grid.ts.
import { ancestry, type LocationIndex } from './locations';
import { plannedEnd } from './positions';
import { daySegments, type Presence } from './presence';
import { isShuttle } from './shuttles';
import type { Group, ScheduleItem } from './types';
import { parseMinutes } from './utils/dates';

export const SNAP = 15;
const DAY = 1440;
// Ohne Endzeit wird ein Punkt so lang gezeichnet
export const DEFAULT_LENGTH = 30;

const down = (m: number) => Math.floor(m / SNAP) * SNAP;
const up = (m: number) => Math.ceil(m / SNAP) * SNAP;
const clamp = (m: number, min: number, max: number) => Math.max(min, Math.min(max, m));

export interface Span {
	start: number;
	// null = keine Endzeit; über 1440 = nach Mitternacht
	end: number | null;
}
export type DragMode = 'move' | 'start' | 'end';

// Neue Zeiten nach dem Ziehen um `by` Minuten: auf 15 Minuten gerastet, mindestens 15 Minuten lang, im
// Tag. Beim Verschieben bleibt die Länge genau gleich, auch wenn sie kein Vielfaches von 15 ist. Wer an einem Rand
// zieht, gibt einem Punkt ohne Endzeit eine: das gezeichnete Ende.
export function dragSpan({ start, end }: Span, mode: DragMode, by: number): Span {
	const snap = (m: number) => Math.round((m + by) / SNAP) * SNAP;
	if (mode === 'start') {
		const stop = end ?? start + DEFAULT_LENGTH;
		return {
			start: clamp(snap(start), 0, Math.max(0, Math.min(down(stop - SNAP), DAY - SNAP))),
			end: stop
		};
	}
	if (mode === 'end')
		return { start, end: clamp(snap(end ?? start + DEFAULT_LENGTH), up(start + SNAP), DAY) };
	const length = end == null ? 0 : end - start;
	// Was schon über Mitternacht geht, darf es weiter
	const latest = end != null && end <= DAY ? down(DAY - length) : DAY - SNAP;
	const to = clamp(snap(start), 0, Math.min(latest, DAY - SNAP));
	return { start: to, end: end == null ? null : to + length };
}

// Auf freier Fläche von `a` nach `b` (Minuten) aufgezogen, in beide Richtungen: auf 15 Minuten nach außen
// gerastet, mindestens 15 Minuten lang, im Tag.
export function drawSpan(a: number, b: number): { start: number; end: number } {
	const start = clamp(down(Math.min(a, b)), 0, DAY - SNAP);
	return { start, end: clamp(up(Math.max(a, b)), start + SNAP, DAY) };
}

// Gezeigte Stunden: um alle Punkte, `pad` Stunden Luft (zum Ziehen und Anlegen)
export function hourRange(items: ScheduleItem[], pad = 0): [number, number] {
	const spans = items.flatMap((i) => {
		const start = parseMinutes(i.time);
		return start == null ? [] : [[start, plannedEnd(i) ?? start + DEFAULT_LENGTH]];
	});
	if (!spans.length) return [8, 20];
	const from = Math.max(0, Math.floor(Math.min(...spans.map((s) => s[0])) / 60) - pad);
	const to = Math.ceil(Math.max(...spans.map((s) => s[1])) / 60) + pad;
	return [from, Math.min(24, Math.max(from + 1, to))];
}

// Wann alle genannten Personen zwischen `from` und `to` (Minuten) frei sind: nicht eingeteilt (Hinweise zählen nicht, Fahrten schon) und da.
export function freeTogether(
	people: { id: number; presences: Presence[] }[],
	items: ScheduleItem[],
	date: string | null,
	[from, to]: [number, number]
): [number, number][] {
	const ids = new Set(people.map((p) => p.id));
	const busy: [number, number][] = items.flatMap((i): [number, number][] => {
		const start = parseMinutes(i.time);
		if (start == null || (i.info && !isShuttle(i)) || !i.personIds.some((id) => ids.has(id)))
			return [];
		return [[start, plannedEnd(i) ?? start + DEFAULT_LENGTH]];
	});
	// Abwesend zählt wie belegt: die Lücken zwischen den Anwesenheiten
	if (date)
		for (const p of people) {
			let at = 0;
			for (const [a, b] of daySegments(p.presences, date)) {
				if (a > at) busy.push([at, a]);
				at = b;
			}
			if (at < DAY) busy.push([at, DAY]);
		}
	const free: [number, number][] = [];
	let at = from;
	for (const [a, b] of [...busy.sort((x, y) => x[0] - y[0]), [to, to]]) {
		if (Math.min(a, to) - at >= SNAP) free.push([at, Math.min(a, to)]);
		at = Math.max(at, b);
	}
	return free;
}

// ---- Farben (Werte --cal-0 … --cal-7 in app.css; 0 = grau) ----------------------
// Rot kommt nicht vor: es heißt „läuft gerade“. Farbe steht nie allein, Art, Ort und Zahl stehen dabei.

export type ColorBy = 'art' | 'ort' | 'gruppe';
export const COLORS_BY: { id: ColorBy; label: string }[] = [
	{ id: 'art', label: 'Art' },
	{ id: 'ort', label: 'Ort' },
	{ id: 'gruppe', label: 'Gruppe' }
];
const HUES = 7;
const color = (n: number) => `var(--cal-${n >= 0 && n < HUES ? n + 1 : 0})`;

// Kräftigkeit in festen Stufen, an jedem Tag gleich: 1–3, 4–10, ab 11 Personen
export const strength = (people: number): 1 | 2 | 3 => (people <= 3 ? 1 : people <= 10 ? 2 : 3);

export interface Hue {
	color: string;
	name: string;
}
// Die sieben Farben gehen an das, was am häufigsten vorkommt; vergeben nach id, damit ein Punkt mehr oder
// weniger nicht alle Farben tauscht. Der Rest ist grau.
function busiest(ids: number[]): (id: number) => string {
	const uses = new Map<number, number>();
	for (const id of ids) uses.set(id, (uses.get(id) ?? 0) + 1);
	const top = [...uses]
		.sort((a, b) => b[1] - a[1] || a[0] - b[0])
		.slice(0, HUES)
		.map(([id]) => id)
		.sort((a, b) => a - b);
	return (id) => color(top.indexOf(id));
}
const GREY = color(-1);

// Eine Farbe je Art, überall dieselbe: Kalender, Listen, Suche und Auswahl der Art
export type ItemKind = 'termin' | 'chore' | 'info' | 'shuttle';
export const KINDS: Record<ItemKind, Hue & { icon: string }> = {
	termin: { color: color(0), name: 'Termin', icon: 'ph-calendar-dot' },
	chore: { color: color(3), name: 'Aufgabe', icon: 'ph-broom' },
	info: { color: GREY, name: 'Hinweis', icon: 'ph-info' },
	shuttle: { color: color(2), name: 'Shuttle', icon: 'ph-van' }
};
export const kindOf = (i: Pick<ScheduleItem, 'fromLocationId' | 'info' | 'chore'>): ItemKind =>
	isShuttle(i) ? 'shuttle' : i.info ? 'info' : i.chore ? 'chore' : 'termin';

// Die Farben eines Punkts: Art und Ort genau eine, Gruppe je beteiligter Gruppe eine (oder keine).
// day: alle Punkte des Tages, auch weggefilterte - so ändert ein Filter keine Farbe.
export function colorizer(
	by: ColorBy,
	groups: Group[],
	index: LocationIndex,
	day: ScheduleItem[]
): (i: ScheduleItem) => Hue[] {
	if (by === 'art') return (i) => [KINDS[kindOf(i)]];
	if (by === 'ort') {
		// Räume zählen zu ihrem Gebäude
		const rootOf = (i: ScheduleItem) =>
			i.locationId == null ? undefined : ancestry(i.locationId, index)[0];
		const colorOf = busiest(day.flatMap((i) => rootOf(i)?.id ?? []));
		return (i) => {
			const root = rootOf(i);
			if (!root) return [{ color: GREY, name: 'Ohne Ort' }];
			const c = colorOf(root.id);
			return [{ color: c, name: c === GREY ? 'Weitere Orte' : root.name }];
		};
	}
	const groupsIn = (i: ScheduleItem) =>
		groups.filter((g) => g.personIds.some((id) => i.personIds.includes(id)));
	const colorOf = busiest(day.flatMap((i) => groupsIn(i).map((g) => g.id)));
	return (i) => {
		const hues = groupsIn(i).map((g) => ({ color: colorOf(g.id), name: g.name }));
		const colored = hues.filter((h) => h.color !== GREY);
		return colored.length < hues.length
			? [...colored, { color: GREY, name: 'Weitere Gruppen' }]
			: colored;
	};
}
