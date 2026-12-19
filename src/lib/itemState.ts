// Überschreibschutz für Programmpunkte: Stand vergleichen, Änderungen beschreiben und zwei
// gleichzeitige Bearbeitungen zusammenführen. Reine Funktionen, geprüft von scripts/check-item-state.ts.
import type { ScheduleItem } from './types';

export interface ItemState {
	dayId: number;
	time: string | null;
	endTime: string | null;
	timeNote: string | null;
	title: string;
	locationId: number | null;
	fromLocationId: number | null;
	shuttleDetail: ScheduleItem['shuttleDetail'];
	vehicleId: number | null;
	teamInfo: boolean;
	info: boolean;
	people: { id: number; driver: boolean }[];
}

// Antwort von updateItem, wenn inzwischen jemand anderes gespeichert hat.
export interface ItemConflict {
	current: ItemState;
	by: string | null;
	at: string | Date | null;
}

const LABEL = {
	dayId: 'Tag',
	time: 'Von',
	endTime: 'Bis',
	timeNote: 'Zeit-Hinweis',
	title: 'Programmpunkt',
	locationId: 'Ort',
	fromLocationId: 'Startort',
	shuttleDetail: 'Slack-Nachricht',
	vehicleId: 'Fahrzeug',
	teamInfo: 'Team-Info',
	info: 'Nur Hinweis'
};
type Field = keyof typeof LABEL;
const FIELDS = Object.keys(LABEL) as Field[];

export const stateOf = (i: ScheduleItem): ItemState => ({
	...(Object.fromEntries(FIELDS.map((k) => [k, i[k]])) as unknown as Omit<ItemState, 'people'>),
	people: i.personIds.map((id) => ({ id, driver: i.driverIds.includes(id) }))
});

const roles = (s: ItemState) => new Map(s.people.map((p) => [p.id, p.driver ? 'fährt' : 'dabei']));
const personIds = (...states: ItemState[]) => [
	...new Set(states.flatMap((s) => s.people.map((p) => p.id)))
];
const changed = (a: ItemState, b: ItemState) =>
	FIELDS.filter((k) => (a[k] ?? null) !== (b[k] ?? null));
const changedPeople = (a: ItemState, b: ItemState) =>
	personIds(a, b).filter((id) => roles(a).get(id) !== roles(b).get(id));

export const sameState = (a: ItemState, b: ItemState) =>
	changed(a, b).length === 0 && changedPeople(a, b).length === 0;

export interface Names {
	person: (id: number) => string;
	location: (id: number) => string;
	day: (id: number) => string;
	vehicle: (id: number) => string;
}

export function describeChanges(before: ItemState, after: ItemState, names: Names): string[] {
	const show = (k: Field, s: ItemState): string => {
		const v = s[k];
		if (typeof v === 'boolean') return v ? 'ja' : 'nein';
		if (v == null || v === '') return '–';
		if (k === 'dayId') return names.day(v as number);
		if (k === 'vehicleId') return names.vehicle(v as number);
		if (k === 'locationId' || k === 'fromLocationId') return names.location(v as number);
		return String(v);
	};
	const was = roles(before);
	const is = roles(after);
	return [
		...changed(before, after).map((k) =>
			k === 'shuttleDetail'
				? 'Slack-Nachricht: andere Auswahl'
				: `${LABEL[k]}: ${show(k, after)} statt ${show(k, before)}`
		),
		...changedPeople(before, after).map((id) =>
			!is.has(id)
				? `Ausgetragen: ${names.person(id)}`
				: !was.has(id)
					? `Eingetragen: ${names.person(id)}${is.get(id) === 'fährt' ? ' (fährt)' : ''}`
					: `${names.person(id)}: ${is.get(id) === 'fährt' ? 'fährt jetzt' : 'fährt nicht mehr'}`
		)
	];
}

// Nur das, was `mine` gegenüber `base` geändert hat, auf `theirs` anwenden.
// clashes: was beide verschieden geändert haben - dort gewinnt `mine`.
export function mergeStates(
	base: ItemState,
	mine: ItemState,
	theirs: ItemState,
	names: Pick<Names, 'person'>
): { merged: ItemState; clashes: string[] } {
	const own = changed(base, mine);
	const other = changed(base, theirs);
	const ownPeople = changedPeople(base, mine);
	const otherPeople = changedPeople(base, theirs);
	const merged: ItemState = { ...theirs, ...Object.fromEntries(own.map((k) => [k, mine[k]])) };
	merged.people = personIds(mine, theirs).flatMap(
		(id) => (ownPeople.includes(id) ? mine : theirs).people.find((p) => p.id === id) ?? []
	);
	return {
		merged,
		clashes: [
			...own
				.filter((k) => other.includes(k) && (mine[k] ?? null) !== (theirs[k] ?? null))
				.map((k) => LABEL[k]),
			...ownPeople
				.filter((id) => otherPeople.includes(id) && roles(mine).get(id) !== roles(theirs).get(id))
				.map(names.person)
		]
	};
}
