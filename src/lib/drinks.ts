// Getränkeliste: Preise lesen und schreiben, Abrechnung je Person. Beträge in Cent.
// Geprüft von scripts/check-drinks.ts.
export interface Drink {
	id: number;
	name: string;
	// kostenlos; sonst zum Selbstzahlen, der Preis kommt oft erst später
	free: boolean;
	priceCents: number | null;
	// Steht unter „Meine Getränke“ zum Antippen
	available: boolean;
}
export interface PersonTally {
	id: number;
	name: string;
	// Sorte → Striche
	counts: Record<number, number>;
}
// Verwaltung (drinks.manage)
export interface DrinkList {
	closedAt: string | Date | null;
	drinks: Drink[];
	people: PersonTally[];
}
interface Stroke {
	id: number;
	drinkId: number;
	at: string | Date;
}
// Die eigene Liste („Meine Getränke“)
export interface MyDrinks {
	closedAt: string | Date | null;
	drinks: Drink[];
	// by: wer den Strich gemacht hat, wenn es jemand anderes war
	mine: (Stroke & { by: string | null })[];
	forOthers: (Stroke & { name: string })[];
	people: { id: number; name: string }[];
}

const EURO = new Intl.NumberFormat('de-DE', { style: 'currency', currency: 'EUR' });
export const euro = (cents: number) => EURO.format(cents / 100);
export const priceInput = (cents: number | null) =>
	cents == null ? '' : (cents / 100).toFixed(2).replace('.', ',');

// „1,50“, „1.5“, „2 €“ → Cent; leer = noch kein Preis (null); Unlesbares = undefined
export function parsePrice(text: string): number | null | undefined {
	const t = text.replace(/€|\s/g, '');
	if (!t) return null;
	const m = /^(\d{1,3})(?:[.,](\d{1,2}))?$/.exec(t);
	return m ? Number(m[1]) * 100 + Number((m[2] ?? '').padEnd(2, '0')) : undefined;
}

export const priceLabel = (d: Drink) =>
	d.free ? 'kostenlos' : d.priceCents == null ? 'Preis folgt' : euro(d.priceCents);

// Was die Striche kosten. missing: bezahlte Sorten mit Strichen, aber ohne Preis - dann ist cents nur
// die Zwischensumme.
export function billOf(drinks: Drink[], counts: Record<number, number>) {
	const paid = drinks.filter((d) => !d.free && counts[d.id]);
	return {
		cents: paid.reduce((sum, d) => sum + (d.priceCents ?? 0) * counts[d.id], 0),
		missing: paid.filter((d) => d.priceCents == null)
	};
}

// Zum Einfügen in eine Nachricht: eine Zeile je Person, die etwas zu zahlen hat
export function billText(drinks: Drink[], people: PersonTally[]): string {
	return people
		.map((p) => ({ p, bill: billOf(drinks, p.counts) }))
		.filter(({ bill }) => bill.cents > 0)
		.map(({ p, bill }) => {
			const list = drinks
				.filter((d) => !d.free && p.counts[d.id])
				.map((d) => `${p.counts[d.id]}× ${d.name}`);
			return `${p.name}: ${euro(bill.cents)} (${list.join(', ')})`;
		})
		.join('\n');
}
