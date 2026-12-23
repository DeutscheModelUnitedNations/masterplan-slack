// Rechnen für die Tagesansichten im Lagebild: Belegung (Schnittmenge), Wege als Bänder, Standorte der
// Fahrzeuge. Reine Funktionen, geprüft von scripts/check-day-routes.ts.
import { plannedEnd } from './positions';
import type { VehicleTrip } from './shuttles';
import { parseMinutes } from './utils/dates';

// Wer kommt in allen Listen vor?
export const inAll = (lists: number[][]): number[] =>
	lists.length ? lists[0].filter((id) => lists.every((l) => l.includes(id))) : [];

// Spalten für alle Wege: jeder Weg liest sich darin von links nach rechts. Ein Ort steht mehrfach da,
// wenn jemand zu ihm zurückkehrt. Der erste Weg gibt die Reihenfolge vor, die übrigen werden eingefügt.
// ponytail: paarweise zusammengeführt, nicht die kürzestmögliche Folge für alle (wäre exponentiell)
export function routeColumns(routes: number[][]): number[] {
	return routes.reduce<number[]>((a, b) => {
		// Länge der längsten gemeinsamen Teilfolge ab (i, j)
		const same = Array.from({ length: a.length + 1 }, () => Array<number>(b.length + 1).fill(0));
		for (let i = a.length - 1; i >= 0; i--)
			for (let j = b.length - 1; j >= 0; j--)
				same[i][j] =
					a[i] === b[j] ? same[i + 1][j + 1] + 1 : Math.max(same[i + 1][j], same[i][j + 1]);
		const out: number[] = [];
		let i = 0;
		let j = 0;
		while (i < a.length && j < b.length) {
			if (a[i] === b[j]) {
				out.push(a[i++]);
				j++;
			} else if (same[i + 1][j] >= same[i][j + 1]) out.push(a[i++]);
			else out.push(b[j++]);
		}
		return [...out, ...a.slice(i), ...b.slice(j)];
	}, []);
}
// In welchen Spalten ein Weg hält (je Station die nächste passende)
export function stopsIn(columns: number[], route: number[]): number[] {
	let at = -1;
	return route.map((loc) => (at = columns.indexOf(loc, at + 1)));
}

export interface VehicleDay {
	// steht von … bis an diesem Ort (null = unbekannt)
	stands: { from: number; to: number; at: number | null }[];
	drives: { trip: VehicleTrip; from: number; to: number }[];
	// Der Plan setzt das Fahrzeug um, ohne dass eine Fahrt es hinbringt (Leerfahrt fehlt)
	jumps: { minutes: number; from: number; to: number }[];
}
// Wo ein Fahrzeug an einem Tag steht und fährt. Es beginnt am Ziel seiner letzten Fahrt an einem
// früheren Tag, sonst am Start seiner ersten Fahrt. Fahrten ohne Uhrzeit zählen nicht mit.
// samePlace: Haus und Raum darin gelten als ein Ort, dazwischen fehlt keine Leerfahrt.
export function vehicleDay(
	trips: VehicleTrip[],
	vehicleId: number,
	date: string,
	samePlace = (a: number, b: number) => a === b
): VehicleDay {
	const own = trips
		.filter((t) => t.vehicleId === vehicleId && parseMinutes(t.time) != null)
		.sort((a, b) => `${a.date} ${a.time}`.localeCompare(`${b.date} ${b.time}`));
	const today = own.filter((t) => t.date === date);
	let at = own.findLast((t) => t.date < date)?.locationId ?? today[0]?.fromLocationId ?? null;
	let since = 0;
	const day: VehicleDay = { stands: [], drives: [], jumps: [] };
	for (const trip of today) {
		const from = parseMinutes(trip.time)!;
		const to = plannedEnd(trip) ?? from;
		if (from > since) day.stands.push({ from: since, to: from, at });
		if (at != null && trip.fromLocationId != null && !samePlace(at, trip.fromLocationId))
			day.jumps.push({ minutes: from, from: at, to: trip.fromLocationId });
		day.drives.push({ trip, from, to });
		at = trip.locationId;
		since = Math.max(since, to);
	}
	if (since < 1440) day.stands.push({ from: since, to: 1440, at });
	return day;
}
