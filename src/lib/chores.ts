// Aufgaben (Spülen, Kochen …): wer wie oft dran ist und wen man als Nächstes einteilt. Jede Aufgabe
// zählt gleich, gezählt wird je Veranstaltung ab dem Einteilen. Geprüft von scripts/check-chores.ts.
import type { Availability } from './presence';
import type { Person } from './types';

export interface Chore {
	id: number;
	title: string;
	dayId: number;
	day: string;
	date: string | Date | null;
	time: string | null;
	personIds: number[];
}

// Aufgaben je Person. except: der gerade offene Punkt, der zählt noch nicht mit.
export function choresByPerson(
	chores: Chore[],
	except: number | null = null
): Map<number, Chore[]> {
	const out = new Map<number, Chore[]>();
	for (const c of chores)
		if (c.id !== except) for (const p of c.personIds) out.set(p, [...(out.get(p) ?? []), c]);
	return out;
}

// Bis zu n Personen, die die ganze Zeit da und frei sind, mit den wenigsten Aufgaben zuerst.
// Bei Gleichstand gilt die Reihenfolge der Liste: Wer eingeteilt wurde, rückt dadurch selbst nach hinten.
export function suggestPeople(
	people: Person[],
	n: number,
	of: {
		selected: Set<number>;
		count: (id: number) => number;
		availability: (p: Person) => Availability;
		busy: (p: Person) => string;
	}
): Person[] {
	return people
		.filter((p) => !of.selected.has(p.id) && of.availability(p) === 'here' && !of.busy(p))
		.toSorted((a, b) => of.count(a.id) - of.count(b.id))
		.slice(0, Math.max(0, n));
}
