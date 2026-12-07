// Shuttles = Programmpunkte mit Startort (fromLocationId). Geteilt von Server und Client.
import { locationPath, type LocationIndex } from './locations';
import type { ScheduleItem } from './types';
import { parseMinutes } from './utils/dates';

type Timed = Pick<ScheduleItem, 'time' | 'endTime'>;

export const isShuttle = (item: Pick<ScheduleItem, 'fromLocationId'>) => item.fromLocationId != null;

// Ort-Spalte: "Landtag › Plenarsaal" oder bei Shuttles "Hotel → Landtag".
export function itemLocationLabel(item: Pick<ScheduleItem, 'locationId' | 'fromLocationId'>, index: LocationIndex): string | null {
	const to = locationPath(item.locationId, index);
	if (item.fromLocationId == null) return to;
	return `${locationPath(item.fromLocationId, index) ?? '?'} → ${to ?? '?'}`;
}

// Zwei Shuttles einer Person zur gleichen Zeit? Ohne Endzeit läuft ein Punkt bis zum nächsten -
// zwischen zwei Shuttles heißt das: sie überschneiden sich nur, wenn sie gleichzeitig beginnen oder
// eine Endzeit in den anderen hineinreicht. Ohne Uhrzeit keine Aussage.
export function overlaps(a: Timed, b: Timed): boolean {
	const as = parseMinutes(a.time);
	const bs = parseMinutes(b.time);
	if (as == null || bs == null) return false;
	const ae = parseMinutes(a.endTime) ?? as;
	const be = parseMinutes(b.endTime) ?? bs;
	return as === bs || (as < be && bs < ae);
}
