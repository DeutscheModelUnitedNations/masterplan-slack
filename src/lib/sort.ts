// Tabellen nach einer Spalte sortieren. Geprüft von scripts/check-sort.ts.
export interface Sort {
	by: string;
	desc: boolean;
}

/** Noch ein Klick auf dieselbe Spalte dreht die Richtung um. */
export const nextSort = (now: Sort, by: string): Sort => ({ by, desc: now.by === by && !now.desc });

/** Leere Werte stehen in beiden Richtungen unten, Gleiches behält seine Reihenfolge. */
export function sortRows<T>(
	rows: T[],
	value: (row: T) => string | number | null | undefined,
	desc: boolean
): T[] {
	const empty = (v: unknown) => v == null || v === '';
	return rows
		.map((row) => ({ row, v: value(row) }))
		.sort((a, b) => {
			if (empty(a.v) || empty(b.v)) return Number(empty(a.v)) - Number(empty(b.v));
			const order =
				typeof a.v === 'number' && typeof b.v === 'number'
					? a.v - b.v
					: String(a.v).localeCompare(String(b.v), 'de', { numeric: true });
			return desc ? -order : order;
		})
		.map(({ row }) => row);
}
