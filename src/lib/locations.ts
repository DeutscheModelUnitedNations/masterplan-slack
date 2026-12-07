// Verschachtelte Orte (Landtag › Plenarsaal) - geteilt von Server und Client. Die Ortsliste einer
// Veranstaltung ist klein, deshalb wird hier einfach über eine Map gelaufen.
import type { Location } from './types';

type Loc = Pick<Location, 'id' | 'name' | 'parentId' | 'lat' | 'lng'>;
export type LocationIndex = Map<number, Loc>;

export const indexLocations = (list: Loc[]): LocationIndex => new Map(list.map((l) => [l.id, l]));

// Kette vom obersten Ort bis zu `id`. Bricht bei unbekannten Eltern (nicht sichtbar) und - nur zur
// Sicherheit - bei einem Zyklus ab.
export function ancestry(id: number, index: LocationIndex): Loc[] {
	const chain: Loc[] = [];
	const seen = new Set<number>();
	for (let cur = index.get(id); cur && !seen.has(cur.id); cur = cur.parentId != null ? index.get(cur.parentId) : undefined) {
		seen.add(cur.id);
		chain.unshift(cur);
	}
	return chain;
}

// "Campus › Landtag › Plenarsaal"
export function locationPath(id: number | null | undefined, index: LocationIndex): string | null {
	if (id == null) return null;
	const chain = ancestry(id, index);
	return chain.length ? chain.map((l) => l.name).join(' › ') : null;
}

// Eigene Koordinate, sonst die des nächsten Eltern-Orts mit Koordinate.
export function locationCoords(id: number, index: LocationIndex): { lat: number; lng: number } | null {
	const withCoords = ancestry(id, index)
		.reverse()
		.find((l) => l.lat != null && l.lng != null);
	return withCoords ? { lat: withCoords.lat!, lng: withCoords.lng! } : null;
}

// Liegt `a` in `b`, `b` in `a`, oder sind beide gleich? Dann gilt der Ort als derselbe (keine Warnung).
export function sameOrNested(a: number, b: number, index: LocationIndex): boolean {
	if (a === b) return true;
	return ancestry(a, index).some((l) => l.id === b) || ancestry(b, index).some((l) => l.id === a);
}

// Baum in Anzeige-Reihenfolge (Tiefensuche, Geschwister nach Name). Orte, deren Eltern-Ort nicht
// in der Liste ist, stehen oben.
export function locationTree<T extends Loc>(list: T[]): { loc: T; depth: number }[] {
	const ids = new Set(list.map((l) => l.id));
	const children = new Map<number | null, T[]>();
	for (const l of list) {
		const key = l.parentId != null && ids.has(l.parentId) ? l.parentId : null;
		children.set(key, [...(children.get(key) ?? []), l]);
	}
	const out: { loc: T; depth: number }[] = [];
	const seen = new Set<number>();
	const walk = (parent: number | null, depth: number) => {
		for (const loc of (children.get(parent) ?? []).sort((a, b) => a.name.localeCompare(b.name, 'de'))) {
			if (seen.has(loc.id)) continue;
			seen.add(loc.id);
			out.push({ loc, depth });
			walk(loc.id, depth + 1);
		}
	};
	walk(null, 0);
	return out;
}

// `id` selbst und alle Orte darunter - als Eltern-Ort für `id` ausgeschlossen (wäre ein Zyklus).
export function descendantsOf(id: number, list: Loc[]): Set<number> {
	const out = new Set([id]);
	let grew = true;
	while (grew) {
		grew = false;
		for (const l of list) {
			if (l.parentId != null && out.has(l.parentId) && !out.has(l.id)) {
				out.add(l.id);
				grew = true;
			}
		}
	}
	return out;
}
