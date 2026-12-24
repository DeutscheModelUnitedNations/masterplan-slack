// Lagebild: wo ist wer, und wo passt es nicht? Reine Funktionen ohne Datenbank - der Server füttert
// sie (services/shuttles.ts), scripts/check-positions.ts prüft sie.
//
// Wo eine Person ist, bestimmen ihre Shuttles, nicht ihre Termine:
//   Tagesbeginn = Startort des Tages, sonst Ende des Vortags, sonst Start des ersten Shuttles.
//   Ein Tag ohne Datum hat keinen Vortag (er steht nur hinten, weil er sich nicht einordnen lässt).
//   Danach die Shuttles des Tages in Zeitreihenfolge: angekommen = am Ziel, losgefahren = unterwegs,
//   „nicht mitgefahren“ = bleibt, wo sie war. Fahrer*innen zählen wie Mitfahrende.
// „Geplant“ nimmt an, dass jedes Shuttle wie geplant fährt; „live“ folgt dem abgehakten Status.
import { ancestry, locationPath, sameOrNested, type LocationIndex } from './locations';
import { availability, presentAt, type Presence } from './presence';
import {
	isShuttle,
	momentLabel,
	outsideRental,
	overlaps,
	vehicleBefore,
	type VehicleTrip
} from './shuttles';
import { seatsLabel, timeLabel, type ScheduleItem, type Vehicle } from './types';
import { parseMinutes } from './utils/dates';

type Item = Pick<
	ScheduleItem,
	| 'id'
	| 'time'
	| 'endTime'
	| 'timeNote'
	| 'title'
	| 'locationId'
	| 'fromLocationId'
	| 'locationLabel'
	| 'sortOrder'
	| 'personIds'
	| 'missedIds'
	| 'info'
> & {
	departedAt: unknown;
	arrivedAt: unknown;
	delayMinutes?: number;
	needed?: number | null;
	driverIds?: number[];
	vehicle?:
		| ({ id: number; name: string; seats: number } & Partial<
				Pick<Vehicle, 'availableFrom' | 'availableUntil'>
		  >)
		| null;
};

export interface DayInput {
	id: number;
	date: string | null;
	items: Item[];
	// personId -> Startort
	starts: Map<number, number>;
}

export type Position =
	{ kind: 'at'; locationId: number } | { kind: 'transit'; itemId: number } | { kind: 'unknown' };

export type WarningKind =
	| 'plan_mismatch'
	| 'live_mismatch'
	| 'chain'
	| 'overlap'
	| 'double_booked'
	| 'absent'
	| 'understaffed'
	| 'no_driving'
	| 'overbooked'
	| 'vehicle_double'
	| 'vehicle_away'
	| 'vehicle_unavailable'
	| 'late_departure'
	| 'late_arrival';
// Planungswarnungen hängen nicht an der Uhrzeit und erscheinen auch im Ablaufplan-Editor.
export const PLANNING_KINDS: WarningKind[] = [
	'plan_mismatch',
	'chain',
	'overlap',
	'double_booked',
	'absent',
	'understaffed',
	'no_driving',
	'overbooked',
	'vehicle_double',
	'vehicle_away',
	'vehicle_unavailable'
];

// Teil eines Warnungstexts: Klartext, Person oder Programmpunkt (im Lagebild als Link).
export type WarningPart =
	string | { personId: number; text: string } | { itemId: number; text: string };

export interface Warning {
	// Enthält die beteiligten Daten: ändern die sich, ist es eine neue Warnung (Stummschalten gilt nicht mehr).
	key: string;
	kind: WarningKind;
	personId: number | null;
	// Doppelbelegung: alle Betroffenen (personId ist dann null)
	personIds?: number[];
	// Doppelbelegung an verschiedenen Orten oder mit einem Shuttle: geht sicher nicht
	apart?: boolean;
	itemId: number;
	// „Leerfahrt fehlt“: wo das Fahrzeug laut Plan steht
	locationId?: number;
	text: string;
	parts: WarningPart[];
}

// Gleiche Ursache bei mehreren Personen = eine Zeile. Der Text nennt die Person nur am Anfang, der Rest
// ist dann wortgleich.
export function groupWarnings<T extends Warning>(
	warnings: T[]
): {
	kind: WarningKind;
	keys: string[];
	itemId: number;
	// alle Betroffenen, auch wenn der Text nur einige nennt
	personIds: number[];
	parts: WarningPart[];
}[] {
	const groups = new Map<
		string,
		{
			kind: WarningKind;
			keys: string[];
			itemId: number;
			personIds: number[];
			who: WarningPart[];
			rest: WarningPart[];
		}
	>();
	for (const w of warnings) {
		const who = w.personId != null ? w.parts[0] : null;
		const rest = who ? w.parts.slice(1) : w.parts;
		const id = who ? JSON.stringify([w.kind, rest]) : w.key;
		const g = groups.get(id) ?? {
			kind: w.kind,
			keys: [] as string[],
			itemId: w.itemId,
			personIds: [] as number[],
			who: [] as WarningPart[],
			rest
		};
		g.keys.push(w.key);
		g.personIds.push(...(w.personIds ?? (w.personId != null ? [w.personId] : [])));
		if (who) g.who.push(...(g.who.length ? [', '] : []), who);
		groups.set(id, g);
	}
	return [...groups.values()].map((g) => ({
		kind: g.kind,
		keys: g.keys,
		itemId: g.itemId,
		personIds: g.personIds,
		parts: [...g.who, ...g.rest]
	}));
}

// Reihenfolge und Überschriften der Warnungen. `urgent`: geht so nicht; der Rest kann gewollt sein oder
// an fehlenden Angaben liegen.
const SECTIONS: { title: string; urgent: boolean; kinds: WarningKind[]; apart?: boolean }[] = [
	{ title: 'Fahrten nicht abgehakt', urgent: true, kinds: ['late_departure', 'late_arrival'] },
	{ title: 'Jetzt am falschen Ort', urgent: true, kinds: ['live_mismatch'] },
	{ title: 'Eingeteilt, aber nicht da', urgent: true, kinds: ['absent'] },
	{
		title: 'Zur gleichen Zeit an zwei Orten',
		urgent: true,
		kinds: ['double_booked'],
		apart: true
	},
	{ title: 'Zur gleichen Zeit in zwei Fahrten', urgent: true, kinds: ['overlap'] },
	{ title: 'Fahrzeug doppelt eingeteilt', urgent: true, kinds: ['vehicle_double'] },
	{ title: 'Fahrzeug nicht verfügbar', urgent: true, kinds: ['vehicle_unavailable'] },
	{ title: 'Zu wenig Plätze', urgent: true, kinds: ['overbooked'] },
	{
		title: 'Fährt, obwohl die Person nicht fahren kann oder will',
		urgent: true,
		kinds: ['no_driving']
	},
	{ title: 'Es fehlen noch Personen', urgent: false, kinds: ['understaffed'] },
	{ title: 'Fahrt startet woanders', urgent: false, kinds: ['chain'] },
	{ title: 'Programmpunkt an einem anderen Ort', urgent: false, kinds: ['plan_mismatch'] },
	{ title: 'Leerfahrt fehlt', urgent: false, kinds: ['vehicle_away'] },
	{
		title: 'Zwei Programmpunkte zur gleichen Zeit',
		urgent: false,
		kinds: ['double_booked'],
		apart: false
	}
];
export type WarningRow = ReturnType<typeof groupWarnings>[number];
export interface WarningSection {
	title: string;
	urgent: boolean;
	rows: WarningRow[];
}
// Wichtige zuerst, nach Art zusammengefasst; leere Abschnitte fehlen.
export const warningSections = (warnings: Warning[]): WarningSection[] =>
	SECTIONS.map(({ title, urgent, kinds, apart }) => ({
		title,
		urgent,
		rows: groupWarnings(
			warnings.filter((w) => kinds.includes(w.kind) && (apart === undefined || !!w.apart === apart))
		)
	})).filter((s) => s.rows.length > 0);

// Text und Teile aus einer Folge von Teilen.
function say(...parts: WarningPart[]): { text: string; parts: WarningPart[] } {
	return { text: parts.map((p) => (typeof p === 'string' ? p : p.text)).join(''), parts };
}

export interface Now {
	// Browser-Lokalzeit, wie überall in der App
	date: string;
	minutes: number;
}

const start = (i: Item) => parseMinutes(i.time);
const byTime = (a: Item, b: Item) =>
	(start(a) ?? 1e9) - (start(b) ?? 1e9) || a.sortOrder - b.sortOrder || a.id - b.id;

// Wo ist Person p laut Plan um `minutes`, ausgehend von ihrem Tagesbeginn? Shuttles, die bis dahin
// beginnen, gelten als gefahren (before: nur die echt davor - für die Frage „wo steigt sie ein?“).
export function plannedFrom(
	dayStart: number | null,
	items: Item[],
	p: number,
	minutes: number,
	before = false
): number | null {
	let pos = dayStart;
	for (const s of items.filter((i) => isShuttle(i) && i.personIds.includes(p)).sort(byTime)) {
		const st = start(s);
		if (st == null || (before ? st >= minutes : st > minutes)) break;
		pos = s.locationId;
	}
	return pos;
}

// Wie plannedFrom, aber während der Fahrt (Beginn bis Endzeit) „unterwegs“ - für die Zeitleiste im
// Lagebild. Ohne Endzeit gilt die Person ab der Abfahrt als angekommen.
export function plannedPosition(
	dayStart: number | null,
	items: Item[],
	p: number,
	minutes: number
): Position {
	const last = items
		.filter((i) => isShuttle(i) && i.personIds.includes(p) && (start(i) ?? Infinity) <= minutes)
		.sort(byTime)
		.at(-1);
	const end = last ? plannedEnd(last) : null;
	if (last && end != null && minutes < end) return { kind: 'transit', itemId: last.id };
	const pos = last ? last.locationId : dayStart;
	return pos == null ? { kind: 'unknown' } : { kind: 'at', locationId: pos };
}

// Geplante Ankunft in Minuten; über Mitternacht (23:45–00:10) zählt sie über 24 Uhr hinaus.
export function plannedEnd(i: Pick<Item, 'time' | 'endTime'>): number | null {
	const st = parseMinutes(i.time);
	const end = parseMinutes(i.endTime);
	return st != null && end != null && end < st ? end + 1440 : end;
}

export function createSituation(days: DayInput[], _index: LocationIndex) {
	const shuttlesOf = (d: DayInput, p: number) =>
		d.items.filter((i) => isShuttle(i) && i.personIds.includes(p)).sort(byTime);

	// Abgehakt und mitgefahren. Frühere Fahrten, die niemand abgehakt hat, zählen nicht.
	const confirmed = (s: Item, p: number) =>
		Boolean(s.departedAt || s.arrivedAt) && !s.missedIds.includes(p);

	function dayStart(idx: number, p: number, live: boolean): number | null {
		const day = days[idx];
		const own = day.starts.get(p);
		if (own != null) return own;
		const prev = idx > 0 && day.date ? dayEnd(idx - 1, p, live) : null;
		return prev ?? shuttlesOf(day, p)[0]?.fromLocationId ?? null;
	}

	function dayEnd(idx: number, p: number, live: boolean): number | null {
		// Live zählt die letzte Fahrt mit bestätigter Ankunft.
		const last = shuttlesOf(days[idx], p)
			.filter((s) => !live || (s.arrivedAt && confirmed(s, p)))
			.at(-1);
		return last ? last.locationId : dayStart(idx, p, live);
	}

	// Jetzt, nach abgehaktem Status.
	function livePosition(idx: number, p: number): Position {
		const last = shuttlesOf(days[idx], p)
			.filter((s) => confirmed(s, p))
			.at(-1);
		if (last && !last.arrivedAt) return { kind: 'transit', itemId: last.id };
		const pos = last ? last.locationId : dayStart(idx, p, true);
		return pos == null ? { kind: 'unknown' } : { kind: 'at', locationId: pos };
	}

	// Laut Plan um `minutes`: alle Shuttles, die bis dahin beginnen, gelten als gefahren.
	const plannedAt = (idx: number, p: number, minutes: number) =>
		plannedFrom(dayStart(idx, p, false), days[idx].items, p, minutes);

	return { shuttlesOf, dayStart, livePosition, plannedAt };
}

// Alle Fahrten mit Fahrzeug an Tagen mit Datum (für „wo steht das Fahrzeug“)
export function vehicleTripsOf(days: DayInput[]): VehicleTrip[] {
	return days.flatMap((d) =>
		d.date
			? d.items
					.filter((i) => isShuttle(i) && i.vehicle)
					.map((i) => ({
						id: i.id,
						vehicleId: i.vehicle!.id,
						date: d.date!,
						time: i.time,
						endTime: i.endTime,
						fromLocationId: i.fromLocationId,
						locationId: i.locationId,
						title: i.title
					}))
			: []
	);
}

// Fehlt vor dieser Fahrt eine Leerfahrt? Das Fahrzeug steht laut Plan (Ziel seiner letzten Fahrt, auch
// vom Vortag) nicht am Start. null = passt oder unbekannt.
export function missingTransfer(
	days: DayInput[],
	index: LocationIndex,
	itemId: number,
	trips = vehicleTripsOf(days)
) {
	const idx = days.findIndex((d) => d.items.some((i) => i.id === itemId));
	const day = days[idx];
	const next = day?.items.find((i) => i.id === itemId);
	if (!day?.date || !next?.vehicle || next.fromLocationId == null || !next.time) return null;
	const { last } = vehicleBefore(trips, next.vehicle.id, {
		id: next.id,
		date: day.date,
		time: next.time,
		endTime: next.endTime
	});
	if (last?.locationId == null || sameOrNested(last.locationId, next.fromLocationId, index))
		return null;
	return { idx, day, next, vehicle: next.vehicle, last, at: last.locationId };
}

// Wer fährt die Leerfahrt, die um `minutes` an `at` beginnt? Zuerst wer die nächste Fahrt fährt, dann
// wer die letzte gefahren hat - jeweils nur, wenn die Person laut Plan dann dort ist. Sonst niemand.
export function transferDriver(
	s: ReturnType<typeof createSituation>,
	idx: number,
	candidates: number[],
	at: number,
	minutes: number,
	index: LocationIndex,
	noDriving: Set<number> = new Set()
): number | null {
	for (const p of candidates) {
		if (noDriving.has(p)) continue;
		const loc = s.plannedAt(idx, p, minutes);
		if (loc != null && sameOrNested(loc, at, index)) return p;
	}
	return null;
}

// Zwei Termine derselben Person zur gleichen Zeit (zwei Shuttles meldet schon 'overlap'). Hinweise zählen nicht.
export const doubleBooked = (
	a: Pick<Item, 'time' | 'endTime' | 'info' | 'fromLocationId'>,
	b: typeof a
): boolean => !a.info && !b.info && !(isShuttle(a) && isShuttle(b)) && overlaps(a, b);

// Eine Warnung pro Paar statt pro Person, verschiedene Orte zuerst: dort geht es sicher nicht.
function doubleBookings(
	items: Item[],
	people: { id: number; name: string }[],
	index: LocationIndex,
	when: (i: Item) => string
): Warning[] {
	const NAMES = 5;
	const near: Warning[] = [];
	const far: Warning[] = [];
	const sorted = [...items].sort(byTime);
	for (const [n, a] of sorted.entries())
		for (const b of sorted.slice(n + 1)) {
			if (!doubleBooked(a, b)) continue;
			const both = people.filter((p) => a.personIds.includes(p.id) && b.personIds.includes(p.id));
			if (both.length === 0) continue;
			const apart =
				!isShuttle(a) &&
				!isShuttle(b) &&
				a.locationId != null &&
				b.locationId != null &&
				ancestry(a.locationId, index)[0]?.id !== ancestry(b.locationId, index)[0]?.id;
			const who = both
				.slice(0, NAMES)
				.flatMap((p, i): WarningPart[] => [...(i ? [', '] : []), { personId: p.id, text: p.name }]);
			const ids = both.map((p) => p.id);
			(apart || isShuttle(a) || isShuttle(b) ? far : near).push({
				key: `double:${a.id}:${b.id}:${a.time}-${a.endTime}:${b.time}-${b.endTime}:${ids}`,
				kind: 'double_booked',
				personId: null,
				personIds: ids,
				apart: apart || isShuttle(a) || isShuttle(b),
				itemId: b.id,
				...say(
					{ itemId: a.id, text: `„${a.title}“` },
					` (${when(a)}) und `,
					{ itemId: b.id, text: `„${b.title}“` },
					` (${when(b)})${apart ? ' an verschiedenen Orten' : ''}: `,
					...who,
					both.length > NAMES ? ` und ${both.length - NAMES} weitere` : ''
				)
			});
		}
	return [...far, ...near];
}

export function situation(
	days: DayInput[],
	dayId: number,
	people: { id: number; name: string; presences?: Presence[]; noDriving?: boolean }[],
	index: LocationIndex,
	now: Now,
	lateMinutes: number
) {
	const idx = days.findIndex((d) => d.id === dayId);
	if (idx < 0)
		return {
			positions: new Map<number, Position>(),
			starts: new Map<number, number | null>(),
			warnings: [] as Warning[]
		};
	const day = days[idx];
	const s = createSituation(days, index);
	const path = (id: number | null) => locationPath(id, index) ?? '?';
	const when = (i: Item) => timeLabel(i) || 'ohne Uhrzeit';
	const shuttleName = (i: Item) => `${when(i)} ${i.locationLabel ?? i.title}`;
	const warnings: Warning[] = [];
	const positions = new Map<number, Position>();
	// Wo jede Person den Tag (laut Plan) beginnt - für den Tagesverlauf.
	const starts = new Map<number, number | null>();
	const isToday = day.date === now.date;
	const events = day.items
		.filter((i) => !isShuttle(i) && !i.info && i.locationId != null && start(i) != null)
		.sort(byTime);

	for (const { id: p, name, presences } of people) {
		const who = { personId: p, text: name };
		const it = (i: Item, text: string) => ({ itemId: i.id, text });
		positions.set(p, s.livePosition(idx, p));
		starts.set(p, s.dayStart(idx, p, false));
		const shuttles = s.shuttlesOf(day, p);
		const there = (i: Item) => availability(presences, day.date, i.time, i.endTime);

		// Eingeteilt, aber laut Anwesenheit nicht (die ganze Zeit) da. Wer fehlt, kann auch nicht am falschen Ort sein.
		for (const i of day.items.filter((i) => !i.info && i.personIds.includes(p))) {
			const a = there(i);
			if (a === 'here') continue;
			warnings.push({
				key: `absent:${p}:${i.id}:${a}:${i.time}-${i.endTime}`,
				kind: 'absent',
				personId: p,
				itemId: i.id,
				...say(
					who,
					a === 'away' ? ': abwesend bei ' : ': nur teilweise anwesend bei ',
					it(i, isShuttle(i) ? `Fahrt ${shuttleName(i)}` : `„${i.title}“`),
					isShuttle(i) ? '.' : ` (${when(i)}).`
				)
			});
		}

		// Termin woanders, als die Shuttles die Person laut Plan hinbringen.
		for (const ev of events.filter((e) => e.personIds.includes(p) && there(e) !== 'away')) {
			const pos = s.plannedAt(idx, p, start(ev)!);
			if (pos != null && !sameOrNested(pos, ev.locationId!, index))
				warnings.push({
					key: `plan:${p}:${ev.id}:${pos}:${ev.locationId}`,
					kind: 'plan_mismatch',
					personId: p,
					itemId: ev.id,
					...say(
						who,
						': ',
						it(ev, `„${ev.title}“`),
						` (${when(ev)}) ist in ${path(ev.locationId)}, laut Plan ist die Person dann aber in ${path(pos)}.`
					)
				});
		}

		// Shuttle startet woanders, als die Person laut Plan gerade ist.
		let pos = s.dayStart(idx, p, false);
		for (const sh of shuttles) {
			if (pos != null && there(sh) !== 'away' && !sameOrNested(pos, sh.fromLocationId!, index))
				warnings.push({
					key: `chain:${p}:${sh.id}:${pos}:${sh.fromLocationId}`,
					kind: 'chain',
					personId: p,
					itemId: sh.id,
					...say(
						who,
						': Fahrt ',
						it(sh, shuttleName(sh)),
						` startet in ${path(sh.fromLocationId)}, laut Plan ist die Person dann aber in ${path(pos)}.`
					)
				});
			pos = sh.locationId;
		}

		// Zwei Shuttles zur gleichen Zeit.
		for (let a = 0; a < shuttles.length; a++)
			for (let b = a + 1; b < shuttles.length; b++)
				if (overlaps(shuttles[a], shuttles[b]))
					warnings.push({
						key: `overlap:${p}:${shuttles[a].id}:${shuttles[b].id}:${shuttles[a].time}-${shuttles[a].endTime}:${shuttles[b].time}-${shuttles[b].endTime}`,
						kind: 'overlap',
						personId: p,
						itemId: shuttles[b].id,
						...say(
							who,
							': zur gleichen Zeit in zwei Fahrten, ',
							it(shuttles[a], shuttleName(shuttles[a])),
							' und ',
							it(shuttles[b], shuttleName(shuttles[b])),
							'.'
						)
					});

		// Live: weicht die echte Position vom Plan ab (z. B. Shuttle verpasst) und passt nicht zum
		// laufenden oder nächsten Termin?
		const live = positions.get(p)!;
		if (
			isToday &&
			presentAt(presences, day.date, now.minutes) &&
			live.kind === 'at' &&
			s.plannedAt(idx, p, now.minutes) !== live.locationId
		) {
			const next = events.find(
				(e) =>
					e.personIds.includes(p) &&
					there(e) !== 'away' &&
					(start(e)! >= now.minutes || (plannedEnd(e) ?? start(e)!) > now.minutes)
			);
			if (next && !sameOrNested(live.locationId, next.locationId!, index))
				warnings.push({
					key: `live:${p}:${next.id}:${live.locationId}`,
					kind: 'live_mismatch',
					personId: p,
					itemId: next.id,
					...say(
						who,
						`: jetzt in ${path(live.locationId)}, aber `,
						it(next, `„${next.title}“`),
						` (${when(next)}) in ${path(next.locationId)}.`
					)
				});
		}
	}

	warnings.push(...doubleBookings(day.items, people, index, when));

	// Mindestbesetzung: gezählt werden alle Eingeteilten, wer davon fehlt, hat eine eigene Warnung
	for (const i of day.items) {
		const n = i.personIds.length;
		if (isShuttle(i) || i.info || !i.needed || n >= i.needed) continue;
		warnings.push({
			key: `understaffed:${i.id}:${i.needed}:${n}`,
			kind: 'understaffed',
			personId: null,
			itemId: i.id,
			...say(
				{ itemId: i.id, text: `„${i.title}“` },
				` (${when(i)}): ${n} von ${i.needed} benötigten Personen eingeteilt.`
			)
		});
	}

	// Fahrzeuge: am Steuer, wer nicht fahren kann/will; überbucht; dasselbe Fahrzeug zweimal zur gleichen Zeit.
	const trip = (i: Item) => ({ itemId: i.id, text: shuttleName(i) });
	const noDriving = new Map(people.filter((p) => p.noDriving).map((p) => [p.id, p.name]));
	const trips = day.items.filter(isShuttle).sort(byTime);
	for (const [n, sh] of trips.entries()) {
		for (const id of sh.driverIds ?? []) {
			const name = noDriving.get(id);
			if (name)
				warnings.push({
					key: `no_driving:${id}:${sh.id}`,
					kind: 'no_driving',
					personId: id,
					itemId: sh.id,
					...say(
						{ personId: id, text: name },
						' kann oder will nicht fahren, ist aber als Fahrer*in eingeteilt: Fahrt ',
						trip(sh),
						'.'
					)
				});
		}
		const v = sh.vehicle;
		if (!v) continue;
		const riding = sh.personIds.filter((id) => !sh.missedIds.includes(id)).length;
		const out = outsideRental(
			{ availableFrom: v.availableFrom ?? null, availableUntil: v.availableUntil ?? null },
			day.date,
			sh.time,
			sh.endTime
		);
		if (out) {
			const edge =
				out === 'from'
					? `erst ab ${momentLabel(v.availableFrom!)}`
					: `nur bis ${momentLabel(v.availableUntil!)}`;
			warnings.push({
				key: `vehicle_unavailable:${sh.id}:${v.id}:${v.availableFrom}-${v.availableUntil}`,
				kind: 'vehicle_unavailable',
				personId: null,
				itemId: sh.id,
				...say(
					`${v.name} ist ${edge} verfügbar, Fahrt `,
					trip(sh),
					` liegt ${out === 'from' ? 'davor' : 'danach'}.`
				)
			});
		}
		if (riding > v.seats)
			warnings.push({
				key: `overbooked:${sh.id}:${v.id}:${v.seats}:${riding}`,
				kind: 'overbooked',
				personId: null,
				itemId: sh.id,
				...say(
					'Fahrt ',
					trip(sh),
					`: ${riding} Personen, aber ${v.name} hat ${seatsLabel(v.seats)}.`
				)
			});
		for (const o of trips.slice(n + 1))
			if (o.vehicle?.id === v.id && overlaps(sh, o))
				warnings.push({
					key: `vehicle_double:${sh.id}:${o.id}:${sh.time}-${sh.endTime}:${o.time}-${o.endTime}`,
					kind: 'vehicle_double',
					personId: null,
					itemId: o.id,
					...say(
						`${v.name} ist zur gleichen Zeit für zwei Fahrten eingeteilt: `,
						trip(sh),
						' und ',
						trip(o),
						'.'
					)
				});
	}

	// Leerfahrt fehlt: Fahrzeug steht laut Plan woanders als am Start
	const vtrips = vehicleTripsOf(days);
	for (const sh of trips) {
		const m = missingTransfer(days, index, sh.id, vtrips);
		if (!m) continue;
		warnings.push({
			key: `vehicle_away:${sh.id}:${m.vehicle.id}:${m.last.id}:${m.at}:${sh.fromLocationId}`,
			kind: 'vehicle_away',
			personId: null,
			itemId: sh.id,
			locationId: m.at!,
			...say(
				`Leerfahrt fehlt: ${m.vehicle.name} steht laut Plan in ${path(m.at)} (nach „${m.last.title}“${m.last.date === day.date ? '' : ` am ${m.last.date.slice(8)}.${m.last.date.slice(5, 7)}.`}), Fahrt `,
				trip(sh),
				` startet in ${path(sh.fromLocationId)}.`
			)
		});
	}

	// Verspätet: nicht losgefahren X Minuten nach Beginn bzw. nicht angekommen X Minuten nach Ende.
	if (day.date && day.date <= now.date) {
		// Minuten seit Mitternacht dieses Tages - am Folgetag über 24 Uhr hinaus
		const minutes =
			now.minutes + ((Date.parse(now.date) - Date.parse(day.date)) / 86_400_000) * 1440;
		for (const sh of day.items.filter(isShuttle)) {
			const st = start(sh);
			const end = plannedEnd(sh);
			// Oft fahren mehrere zur gleichen Zeit dieselbe Strecke, der Titel unterscheidet sie.
			const vehicle = sh.locationLabel && sh.title ? ` („${sh.title}“)` : '';
			const allowed = lateMinutes + (sh.delayMinutes ?? 0);
			const suffix = sh.delayMinutes ? `:+${sh.delayMinutes}` : '';
			if (st != null && !sh.departedAt && minutes > st + allowed)
				warnings.push({
					key: `late_dep:${sh.id}:${sh.time}${suffix}`,
					kind: 'late_departure',
					personId: null,
					itemId: sh.id,
					...say(
						'Fahrt ',
						{ itemId: sh.id, text: shuttleName(sh) },
						`${vehicle} ist noch nicht losgefahren.`
					)
				});
			if (end != null && sh.departedAt && !sh.arrivedAt && minutes > end + allowed)
				warnings.push({
					key: `late_arr:${sh.id}:${sh.endTime}${suffix}`,
					kind: 'late_arrival',
					personId: null,
					itemId: sh.id,
					...say(
						'Fahrt ',
						{ itemId: sh.id, text: shuttleName(sh) },
						`${vehicle} ist noch nicht angekommen.`
					)
				});
		}
	}

	return { positions, starts, warnings };
}
