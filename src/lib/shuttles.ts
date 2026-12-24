// Shuttles = Programmpunkte mit Startort (fromLocationId). Geteilt von Server und Client.
import { locationPath, type LocationIndex } from './locations';
import type { ScheduleItem } from './types';
import { count } from './utils/count';
import { parseMinutes, shiftDate } from './utils/dates';

type Timed = Pick<ScheduleItem, 'time' | 'endTime'>;

export const isShuttle = (item: Pick<ScheduleItem, 'fromLocationId'>) =>
	item.fromLocationId != null;

// Ort-Spalte: "Landtag › Plenarsaal" oder bei Shuttles "Hotel → Landtag".
export function itemLocationLabel(
	item: Pick<ScheduleItem, 'locationId' | 'fromLocationId'>,
	index: LocationIndex
): string | null {
	const to = locationPath(item.locationId, index);
	if (item.fromLocationId == null) return to;
	return `${locationPath(item.fromLocationId, index) ?? '?'} → ${to ?? '?'}`;
}

// Zwei Shuttles (oder Termine) einer Person zur gleichen Zeit? Ohne Endzeit läuft ein Punkt bis zum nächsten -
// zwischen zwei Shuttles heißt das: sie überschneiden sich nur, wenn sie gleichzeitig beginnen oder
// eine Endzeit in den anderen hineinreicht. Ohne Uhrzeit keine Aussage.
export function overlaps(a: Timed, b: Timed): boolean {
	const as = parseMinutes(a.time);
	const bs = parseMinutes(b.time);
	if (as == null || bs == null) return false;
	// Ende vor Beginn: über Mitternacht
	const end = (t: Timed, start: number) => {
		const e = parseMinutes(t.endTime) ?? start;
		return e < start ? e + 1440 : e;
	};
	const ae = end(a, as);
	const be = end(b, bs);
	return as === bs || (as < be && bs < ae);
}

export const DELAYS = [5, 10, 15, 20, 30, 45, 60];
// "+10 Min., Abfahrt ca. 08:10"; unterwegs die Ankunft (nur mit Endzeit). Leer = pünktlich oder schon da.
export function delayText(
	item: Pick<ScheduleItem, 'time' | 'endTime' | 'delayMinutes' | 'departedAt' | 'arrivedAt'>
): string {
	if (!item.delayMinutes || item.arrivedAt) return '';
	const planned = parseMinutes(item.departedAt ? item.endTime : item.time);
	const pad = (n: number) => String(n).padStart(2, '0');
	const at = planned == null ? null : (planned + item.delayMinutes) % 1440;
	return `+${item.delayMinutes} Min.${at == null ? '' : `, ${item.departedAt ? 'Ankunft' : 'Abfahrt'} ca. ${pad(Math.floor(at / 60))}:${pad(at % 60)}`}`;
}

// Was die Slack-Nachricht zu einem Shuttle zusätzlich zeigt - pro Shuttle im Editor gewählt.
export type ShuttleDetail = ScheduleItem['shuttleDetail'];
export const SHUTTLE_DETAILS: { id: ShuttleDetail; label: string }[] = [
	{ id: 'line', label: 'Keine Namen' },
	{ id: 'driver', label: 'Nur Fahrer*innen' },
	{
		id: 'roles',
		label: 'Je nach Rolle: wer fährt, sieht die Mitfahrenden, alle anderen die Fahrer*innen'
	},
	{ id: 'all', label: 'Alle Namen' }
];
export const DEFAULT_SHUTTLE_DETAIL: ShuttleDetail = 'all';

export const driversLabel = (n: number) => count(n, 'Fahrer*in', 'Fahrer*innen');

// Zusatz für Person `personId` zu einem Shuttle, z. B. "Fahrer*in: Anna; Mitfahrende: Ben, Cem".
// Stern statt Doppelpunkt, weil Slack „:in:“ als Emoji lesen könnte.
export function shuttleDetailText(
	item: Pick<ScheduleItem, 'personIds' | 'driverIds'>,
	personId: number,
	detail: ShuttleDetail,
	nameOf: (id: number) => string | undefined
): string {
	const list = (ids: number[]) => ids.map(nameOf).filter(Boolean).join(', ') || '–';
	const drivers = `Fahrer*${item.driverIds.length > 1 ? 'innen' : 'in'}: ${list(item.driverIds)}`;
	const passengers = `Mitfahrende: ${list(item.personIds.filter((id) => !item.driverIds.includes(id)))}`;
	if (detail === 'driver') return drivers;
	if (detail === 'roles') return item.driverIds.includes(personId) ? passengers : drivers;
	if (detail === 'all') return `${drivers}; ${passengers}`;
	return '';
}

// Fahrt eines Fahrzeugs, für „wo steht es“ und „ist es frei“ (Programmpunkt-Dialog)
export interface VehicleTrip extends Timed {
	id: number;
	vehicleId: number;
	date: string;
	fromLocationId: number | null;
	locationId: number | null;
	title: string;
	driverIds?: number[];
	// Der Tag ist noch in Planung
	planning?: boolean;
}

// Wo steht das Fahrzeug vor dieser Fahrt (Ziel seiner letzten Fahrt davor, auch an Vortagen), und
// welche seiner Fahrten liegt zeitgleich? Fahrten ohne Uhrzeit zählen nicht mit.
export function vehicleBefore(
	trips: VehicleTrip[],
	vehicleId: number,
	self: { id: number | null; date: string; time: string | null; endTime?: string | null }
) {
	const start = parseMinutes(self.time);
	const own = trips.filter(
		(t) => t.vehicleId === vehicleId && t.id !== self.id && parseMinutes(t.time) != null
	);
	const busy =
		start == null
			? null
			: (own.find(
					(t) =>
						t.date === self.date && overlaps(t, { time: self.time, endTime: self.endTime ?? null })
				) ?? null);
	const key = (t: { date: string; time: string | null }) => `${t.date} ${t.time}`;
	const last =
		start == null
			? null
			: (own
					.filter((t) => key(t) < key({ date: self.date, time: self.time }))
					.sort((a, b) => key(a).localeCompare(key(b)))
					.at(-1) ?? null);
	return { busy, last };
}

// ---- Fahrt aufteilen ----
// Titel ohne „ (2/3)“ am Ende; mit Nummer, wenn es mehr als eine Teilfahrt gibt.
export const splitBase = (title: string) => title.replace(/\s*\(\d+\/\d+\)$/, '');
export const splitTitle = (title: string, n: number, of: number) =>
	of > 1 ? `${splitBase(title)} (${n}/${of})` : splitBase(title);

// Gleichmäßig (nach Anteil belegter Plätze), kleine Fahrzeuge zuerst füllen oder große zuerst
export type SplitMode = 'even' | 'small' | 'large';
// Was beim Ändern einer Teilfahrt für die anderen übernommen werden kann
export type SplitField = 'route' | 'title' | 'time' | 'more';
export interface SplitPart {
	vehicleId: number;
	personIds: number[];
	driverIds: number[];
}

// Verteilt die Personen einer Fahrt auf Fahrzeuge (Reihenfolge = Auswahl). Je Fahrzeug eine Fahrer*in:
// wer in der Fahrt schon fährt, sonst wer das Fahrzeug zuletzt gefahren hat und mitfährt - nie wer
// nicht fahren kann/will, zur Not irgendwer, der fahren kann/will. Dann bleiben Gruppen zusammen (je Person ihre kleinste Gruppe): die größten
// zuerst, jeweils ins Fahrzeug mit den meisten freien Plätzen, eine zu große Gruppe wird geteilt.
// Wohin, bestimmt `mode`. Reichen die Plätze nicht, landen die Übrigen im am wenigsten vollen Fahrzeug.
export function planSplit(
	personIds: number[],
	vehicles: { id: number; seats: number }[],
	opts: {
		mode?: SplitMode;
		drivers?: number[];
		lastDrivers?: Map<number, number[]>;
		noDriving?: Set<number>;
		groups?: { id: number; personIds: number[] }[];
	} = {}
): SplitPart[] {
	const parts = vehicles.map((v) => ({ v, personIds: [] as number[], driverIds: [] as number[] }));
	if (!parts.length) return [];
	const placed = new Set<number>();
	const canDrive = (p: number) =>
		personIds.includes(p) && !placed.has(p) && !opts.noDriving?.has(p);
	for (const part of parts) {
		const d =
			(opts.drivers ?? []).find(canDrive) ??
			(opts.lastDrivers?.get(part.v.id) ?? []).find(canDrive);
		if (d == null) continue;
		part.personIds.push(d);
		part.driverIds.push(d);
		placed.add(d);
	}
	// Sonst irgendwer, der fahren kann/will: jedes Fahrzeug braucht jemanden am Steuer
	for (const part of parts.filter((x) => !x.driverIds.length)) {
		const d = personIds.find(canDrive);
		if (d == null) break;
		part.personIds.push(d);
		part.driverIds.push(d);
		placed.add(d);
	}
	// Kleinste Gruppe je Person (Gleichstand: kleinere id); ohne Gruppe allein
	const groups = [...(opts.groups ?? [])].sort(
		(a, b) => a.personIds.length - b.personIds.length || a.id - b.id
	);
	const chunks = new Map<string, number[]>();
	for (const p of personIds) {
		if (placed.has(p)) continue;
		const key = String(groups.find((g) => g.personIds.includes(p))?.id ?? `p${p}`);
		chunks.set(key, [...(chunks.get(key) ?? []), p]);
	}
	type Part = (typeof parts)[number];
	const free = (part: Part) => part.v.seats - part.personIds.length;
	const fill = (part: Part) => part.personIds.length / Math.max(1, part.v.seats);
	const mode = opts.mode ?? 'even';
	// Reihenfolge der Kandidaten; genommen wird das erste Fahrzeug, in das die ganze Gruppe passt,
	// sonst das erste mit freiem Platz, sonst (überbucht) das am wenigsten volle.
	const order = () =>
		[...parts].sort((a, b) =>
			mode === 'even'
				? fill(a) - fill(b)
				: mode === 'small'
					? a.v.seats - b.v.seats
					: b.v.seats - a.v.seats
		);
	const pick = (n: number) => {
		const o = order();
		return (
			o.find((x) => free(x) >= n) ??
			o.find((x) => free(x) > 0) ??
			[...parts].sort((a, b) => fill(a) - fill(b))[0]
		);
	};
	for (const chunk of [...chunks.values()].sort((a, b) => b.length - a.length)) {
		let rest = chunk;
		while (rest.length) {
			const part = pick(rest.length);
			const take = free(part) > 0 ? rest.slice(0, free(part)) : rest;
			part.personIds.push(...take);
			rest = rest.slice(take.length);
		}
	}
	return parts.map((p) => ({ vehicleId: p.v.id, personIds: p.personIds, driverIds: p.driverIds }));
}

// ---- Mietzeitraum ----
// Liegt eine Fahrt (Tag, Ab-/Ankunft) außerhalb des Mietzeitraums? Dann der verletzte Rand, sonst null.
export function outsideRental(
	v: { availableFrom: string | null; availableUntil: string | null },
	date: string | null,
	time: string | null,
	endTime: string | null
): 'from' | 'until' | null {
	if (!date || !time) return null;
	const start = `${date}T${time}`;
	// Ankunft vor der Abfahrt heißt: am nächsten Tag
	const endDate = endTime && endTime < time ? shiftDate(date, 1) : date;
	const end = `${endDate}T${endTime ?? time}`;
	if (v.availableFrom && start < v.availableFrom) return 'from';
	if (v.availableUntil && end > v.availableUntil) return 'until';
	return null;
}
// „Mo 09.03. 10:00“
export const momentLabel = (m: string) =>
	`${new Date(`${m.slice(0, 10)}T12:00`).toLocaleDateString('de-DE', { weekday: 'short' })} ${m.slice(8, 10)}.${m.slice(5, 7)}. ${m.slice(11, 16)}`;
