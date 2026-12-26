// Der Filter in der URL, geteilt von Ablaufplan und Lagebild: ?filter=p12.g3.o5.f2
// (Person, Gruppe, Ort, Fahrzeug). Gleiches ergänzt sich (Personen und Gruppen zählen als eins),
// Verschiedenes schränkt weiter ein. Geprüft von scripts/check-filter.ts.
import { descendantsOf } from './locations';
import {
	vehicleLabel,
	type Group,
	type Location,
	type Person,
	type ScheduleItem,
	type Vehicle
} from './types';

export type FilterKind = 'p' | 'g' | 'o' | 'f';
export interface FilterOption {
	key: string;
	name: string;
	// steht rechts in der Vorschlagsliste, solange es keinen eigenen Hinweis gibt
	note: string;
}

export const parseFilter = (text: string | null): string[] => [
	...new Set((text ?? '').split('.').filter((k) => /^[pgof]\d+$/.test(k)))
];

// null = nicht eingeschränkt
export interface Selection {
	people: Set<number> | null;
	places: Set<number> | null;
	vehicles: Set<number> | null;
}
export function selectionOf(
	keys: string[],
	groups: Pick<Group, 'id' | 'personIds'>[],
	locations: Location[] = []
): Selection {
	const ids = (kind: FilterKind) =>
		keys.filter((k) => k[0] === kind).map((k) => Number(k.slice(1)));
	const some = (kinds: FilterKind[], list: number[]) =>
		keys.some((k) => kinds.includes(k[0] as FilterKind)) ? new Set(list) : null;
	return {
		people: some(
			['p', 'g'],
			[...ids('p'), ...groups.filter((g) => ids('g').includes(g.id)).flatMap((g) => g.personIds)]
		),
		// samt Unterorten
		places: some(
			['o'],
			ids('o').flatMap((id) => [...descendantsOf(id, locations)])
		),
		vehicles: some(['f'], ids('f'))
	};
}

export const matchesItem = (
	s: Selection,
	i: Pick<ScheduleItem, 'personIds' | 'locationId' | 'fromLocationId' | 'vehicleId'>
): boolean =>
	(!s.people || i.personIds.some((id) => s.people!.has(id))) &&
	(!s.places || [i.locationId, i.fromLocationId].some((id) => id != null && s.places!.has(id))) &&
	(!s.vehicles || (i.vehicleId != null && s.vehicles.has(i.vehicleId)));

export const filterOptions = (o: {
	people: Person[];
	groups: Group[];
	locations?: Location[];
	vehicles?: Vehicle[];
}): FilterOption[] => [
	...o.groups.map((g) => ({ key: `g${g.id}`, name: g.name, note: 'Gruppe' })),
	...o.people.map((p) => ({ key: `p${p.id}`, name: p.name, note: '' })),
	...(o.locations ?? []).map((l) => ({ key: `o${l.id}`, name: l.name, note: 'Ort' })),
	...(o.vehicles ?? []).map((v) => ({ key: `f${v.id}`, name: vehicleLabel(v), note: 'Fahrzeug' }))
];
