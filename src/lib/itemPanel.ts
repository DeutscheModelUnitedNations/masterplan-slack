// Reine Logik des Programmpunkt-Dialogs (ItemPanel.svelte): Fahrzeug-Hinweise und -Vorschlag, wer laut
// Plan wo ist, Teilfahrten. Ohne Svelte, damit scripts/check-item-panel.ts sie prüfen kann.
import type { ItemState } from './itemState';
import { sameOrNested, type LocationIndex } from './locations';
import { doubleBooked, plannedFrom } from './positions';
import {
	isShuttle,
	outsideRental,
	overlaps,
	splitBase,
	vehicleBefore,
	type SplitField,
	type VehicleTrip
} from './shuttles';
import type { ScheduleItem, Vehicle } from './types';
import { parseMinutes } from './utils/dates';

// Die Fahrt, wie sie gerade im Dialog steht
export interface TripDraft {
	id: number | null;
	date: string | null;
	time: string | null;
	endTime: string | null;
	fromLocationId: number | null;
}

// busy: zeitgleich anders verplant; at: steht laut Plan dort statt am Start; atStart: laut Plan am Start
// (nicht nur „unbekannt“); out: außerhalb des Mietzeitraums
export interface VehicleNote {
	busy: VehicleTrip | null;
	at: number | null;
	atStart: boolean;
	out: 'from' | 'until' | null;
	last: VehicleTrip | null;
}
export function vehicleNote(
	v: Vehicle,
	trips: VehicleTrip[],
	t: TripDraft,
	index: LocationIndex
): VehicleNote {
	if (!t.date) return { busy: null, at: null, atStart: false, out: null, last: null };
	const out = outsideRental(v, t.date, t.time, t.endTime);
	const { busy, last } = vehicleBefore(trips, v.id, {
		id: t.id,
		date: t.date,
		time: t.time,
		endTime: t.endTime
	});
	const known = last?.locationId != null && t.fromLocationId != null;
	const here = known && sameOrNested(last!.locationId!, t.fromLocationId!, index);
	return { busy, at: known && !here ? last!.locationId : null, atStart: here, out, last };
}
const fine = (n: VehicleNote) => !n.busy && n.at == null && !n.out;

// Vorschlag: frei, nicht woanders, verfügbar, genug Plätze; am Start bekannt vor unbekannt, dann das
// kleinste passende. Nur wenn noch keins gewählt ist oder das gewählte ein Problem hat.
export function suggestVehicle(
	vehicles: Vehicle[],
	trips: VehicleTrip[],
	t: TripDraft,
	riders: number,
	chosenId: number | null,
	index: LocationIndex
) {
	if (!t.time || !t.date) return null;
	const notes = vehicles.map((v) => ({ v, n: vehicleNote(v, trips, t, index) }));
	const best = notes
		.filter(({ v, n }) => fine(n) && v.seats >= riders)
		.sort((a, b) => Number(b.n.atStart) - Number(a.n.atStart) || a.v.seats - b.v.seats)[0];
	if (!best || best.v.id === chosenId) return null;
	const chosen = notes.find(({ v }) => v.id === chosenId);
	if (chosen && fine(chosen.n) && riders <= chosen.v.seats) return null;
	return best;
}

// Wer ist laut Plan zu Beginn am Ziel-Ort (beim Shuttle: am Start)? here: alle dort; elsewhere: Person →
// wo sie stattdessen ist. Ohne Ort oder Uhrzeit: nichts.
export function placesAt(
	plan: { starts: Map<number, number | null>; shuttles: ScheduleItem[] } | null,
	personIds: number[],
	o: { itemId: number | null; target: number | null; time: string | null; shuttle: boolean },
	index: LocationIndex
) {
	const here: number[] = [];
	const elsewhere = new Map<number, number>();
	const minutes = parseMinutes(o.time);
	if (!plan || o.target == null || minutes == null) return { here, elsewhere };
	const others = plan.shuttles.filter((s) => s.id !== o.itemId);
	for (const p of personIds) {
		const pos = plannedFrom(plan.starts.get(p) ?? null, others, p, minutes, o.shuttle);
		if (pos == null) continue;
		if (sameOrNested(pos, o.target, index)) here.push(p);
		else elsewhere.set(p, pos);
	}
	return { here, elsewhere };
}

// Was jede Person zur selben Zeit schon hat (andere Termine und Fahrten desselben Tages, nach Uhrzeit).
// Hinweise zählen nicht, außer bei zwei Fahrten: die schließen sich immer aus.
export function busyAt(
	self: Pick<ScheduleItem, 'time' | 'endTime' | 'info' | 'fromLocationId'> & { id: number | null },
	dayItems: ScheduleItem[]
): Map<number, ScheduleItem[]> {
	const out = new Map<number, ScheduleItem[]>();
	for (const other of dayItems.toSorted((a, b) => (a.time ?? '').localeCompare(b.time ?? ''))) {
		const clash =
			isShuttle(self) && isShuttle(other) ? overlaps(self, other) : doubleBooked(self, other);
		if (other.id === self.id || !clash) continue;
		for (const p of other.personIds) out.set(p, [...(out.get(p) ?? []), other]);
	}
	return out;
}

// Teilfahrten derselben Aufteilung nach Uhrzeit; no = Nummer dieser Fahrt (1 …)
export function splitSiblings(dayItems: ScheduleItem[], item: ScheduleItem | null) {
	if (!item?.splitId) return { siblings: [] as ScheduleItem[], no: 0 };
	const all = dayItems.filter((i) => i.splitId === item.splitId && i.id !== item.id).concat(item);
	all.sort((a, b) => (a.time ?? '').localeCompare(b.time ?? '') || a.id - b.id);
	return {
		siblings: all.filter((i) => i.id !== item.id),
		no: all.findIndex((i) => i.id === item.id) + 1
	};
}

// Was an einer Teilfahrt geändert wurde und für die anderen übernommen werden kann (Uhrzeit als Verschiebung)
export function splitChanges(
	was: ItemState,
	now: ItemState
): { fields: SplitField[]; labels: string[]; shift: number; endShift: number } {
	const old = parseMinutes(was.time);
	const neu = parseMinutes(now.time);
	const shift = old != null && neu != null ? neu - old : 0;
	// „Bis“ verschiebt sich für sich, auch über Mitternacht (23:50 → 00:10 sind +20). Fehlt es, gilt die
	// Verschiebung der Abfahrt, damit die anderen ihre Dauer behalten.
	const endOf = (s: ItemState) => {
		const end = parseMinutes(s.endTime);
		return end != null && end < (parseMinutes(s.time) ?? 0) ? end + 1440 : end;
	};
	const oldEnd = endOf(was);
	const newEnd = endOf(now);
	const endShift = oldEnd != null && newEnd != null ? newEnd - oldEnd : shift;
	const by = (label: string, m: number) => `${label} (${m > 0 ? '+' : '−'}${Math.abs(m)} Min.)`;
	const changes: [SplitField, string][] = [];
	if (now.fromLocationId !== was.fromLocationId || now.locationId !== was.locationId)
		changes.push(['route', 'Strecke']);
	if (splitBase(now.title) !== splitBase(was.title)) changes.push(['title', 'Titel']);
	if (shift && shift === endShift) changes.push(['time', by('Uhrzeit', shift)]);
	else if (shift || endShift)
		changes.push([
			'time',
			[shift && by('„Von“', shift), endShift && by('„Bis“', endShift)].filter(Boolean).join(', ')
		]);
	if (
		now.teamInfo !== was.teamInfo ||
		now.shuttleDetail !== was.shuttleDetail ||
		now.timeNote !== was.timeNote
	)
		changes.push(['more', 'weitere Angaben']);
	return { fields: changes.map(([f]) => f), labels: changes.map(([, l]) => l), shift, endShift };
}
