// Getränkeliste: Sorten und Striche je Veranstaltung. Ein Strich ist eine Zeile; zurücknehmen löscht sie.
// Ist die Liste geschlossen (events.drinks_closed_at), ändert sich kein Strich mehr, nur noch Preise.
import { error } from '@sveltejs/kit';
import { and, count, eq } from 'drizzle-orm';
import ExcelJS from 'exceljs';
import { billOf, type Drink, type DrinkList, type MyDrinks } from '#lib/drinks.ts';
import { db, schema, type Executor } from '#api/db/db.ts';

const { drinks, drinkStrokes, events, people } = schema;
const CLOSED = 'Die Getränkeliste ist schon geschlossen.';

const listDrinks = (eventId: number): Promise<Drink[]> =>
	db
		.select({
			id: drinks.id,
			name: drinks.name,
			free: drinks.free,
			priceCents: drinks.priceCents,
			available: drinks.available
		})
		.from(drinks)
		.where(eq(drinks.eventId, eventId))
		.orderBy(drinks.name);

const closedAtOf = async (eventId: number) => {
	const [row] = await db
		.select({ at: events.drinksClosedAt })
		.from(events)
		.where(eq(events.id, eventId));
	return row?.at ?? null;
};

// Sperrt die Veranstaltung bis zum Ende der Transaktion: Schließen wartet auf laufende Striche.
async function requireOpen(q: Executor, eventId: number) {
	const [row] = await q
		.select({ at: events.drinksClosedAt })
		.from(events)
		.where(eq(events.id, eventId))
		.for('share');
	if (!row) error(404, 'Veranstaltung nicht gefunden.');
	if (row.at) error(400, CLOSED);
}

/** Die Person dieser Login-E-Mail im Jahrgang der Veranstaltung (wie „Mein Plan“, kein Raten) */
async function me(email: string | null, eventId: number) {
	if (!email) return null;
	const [row] = await db
		.select({ id: people.id, name: people.name, editionId: people.editionId })
		.from(people)
		.innerJoin(events, eq(events.editionId, people.editionId))
		.where(and(eq(events.id, eventId), eq(people.email, email)));
	return row ?? null;
}

// ---- Eigene Liste ----
export async function myDrinks(email: string | null, eventId: number): Promise<MyDrinks | null> {
	const self = await me(email, eventId);
	if (!self) return null;
	const strokes = await db
		.select({
			id: drinkStrokes.id,
			drinkId: drinkStrokes.drinkId,
			at: drinkStrokes.createdAt,
			by: drinkStrokes.byName,
			byId: drinkStrokes.byId,
			personId: drinkStrokes.personId,
			name: people.name
		})
		.from(drinkStrokes)
		.innerJoin(drinks, eq(drinks.id, drinkStrokes.drinkId))
		.innerJoin(people, eq(people.id, drinkStrokes.personId))
		.where(eq(drinks.eventId, eventId))
		.orderBy(drinkStrokes.id);
	const mine = strokes.filter((s) => s.personId === self.id);
	const list = await listDrinks(eventId);
	const used = new Set(mine.map((s) => s.drinkId));
	return {
		closedAt: await closedAtOf(eventId),
		drinks: list.filter((d) => d.available || used.has(d.id)),
		mine: mine.map(({ id, drinkId, at, by }) => ({ id, drinkId, at, by })),
		forOthers: strokes
			.filter((s) => s.byId === self.id && s.personId !== self.id)
			.map(({ id, drinkId, at, name }) => ({ id, drinkId, at, name })),
		people: (
			await db
				.select({ id: people.id, name: people.name })
				.from(people)
				.where(eq(people.editionId, self.editionId))
				.orderBy(people.name)
		).filter((p) => p.id !== self.id)
	};
}

export async function addStroke(
	email: string | null,
	drinkId: number,
	personId: number | null
): Promise<number> {
	const [drink] = await db.select().from(drinks).where(eq(drinks.id, drinkId));
	const self = drink && (await me(email, drink.eventId));
	if (!drink || !self) error(403, 'Du stehst nicht in dieser Veranstaltung.');
	if (!drink.available) error(400, 'Diese Sorte gibt es gerade nicht.');
	const forOther = personId != null && personId !== self.id;
	if (forOther) {
		const [other] = await db
			.select({ id: people.id })
			.from(people)
			.where(and(eq(people.id, personId), eq(people.editionId, self.editionId)));
		if (!other) error(400, 'Gehört zu einer anderen Veranstaltung.');
	}
	return db.transaction(async (tx) => {
		await requireOpen(tx, drink.eventId);
		const [row] = await tx
			.insert(drinkStrokes)
			.values({
				drinkId,
				personId: forOther ? personId : self.id,
				byId: self.id,
				byName: forOther ? self.name : null
			})
			.returning({ id: drinkStrokes.id });
		return row.id;
	});
}

// Zurücknehmen darf, für wen der Strich ist und wer ihn gemacht hat.
export async function removeStroke(email: string | null, id: number): Promise<void> {
	const [stroke] = await db
		.select({
			personId: drinkStrokes.personId,
			byId: drinkStrokes.byId,
			eventId: drinks.eventId
		})
		.from(drinkStrokes)
		.innerJoin(drinks, eq(drinks.id, drinkStrokes.drinkId))
		.where(eq(drinkStrokes.id, id));
	const self = stroke && (await me(email, stroke.eventId));
	if (!stroke || !self || (stroke.personId !== self.id && stroke.byId !== self.id))
		error(403, 'Diesen Strich kannst du nicht zurücknehmen.');
	await db.transaction(async (tx) => {
		await requireOpen(tx, stroke.eventId);
		await tx.delete(drinkStrokes).where(eq(drinkStrokes.id, id));
	});
}

// ---- Verwaltung ----
export async function drinkList(eventId: number): Promise<DrinkList> {
	const rows = await db
		.select({
			personId: people.id,
			name: people.name,
			drinkId: drinkStrokes.drinkId,
			n: count()
		})
		.from(drinkStrokes)
		.innerJoin(drinks, eq(drinks.id, drinkStrokes.drinkId))
		.innerJoin(people, eq(people.id, drinkStrokes.personId))
		.where(eq(drinks.eventId, eventId))
		.groupBy(people.id, drinkStrokes.drinkId)
		.orderBy(people.name);
	const tallies = new Map<number, DrinkList['people'][number]>();
	for (const r of rows) {
		const p = tallies.get(r.personId) ?? { id: r.personId, name: r.name, counts: {} };
		p.counts[r.drinkId] = r.n;
		tallies.set(r.personId, p);
	}
	return {
		closedAt: await closedAtOf(eventId),
		drinks: await listDrinks(eventId),
		people: [...tallies.values()]
	};
}

export async function eventOfDrink(id: number): Promise<number> {
	const [row] = await db.select({ eventId: drinks.eventId }).from(drinks).where(eq(drinks.id, id));
	if (!row) error(404, 'Sorte nicht gefunden.');
	return row.eventId;
}

export async function saveDrink(
	eventId: number,
	id: number | null,
	input: { name: string; free: boolean; priceCents: number | null; available: boolean }
): Promise<number> {
	const name = input.name.trim();
	if (!name) error(400, 'Name fehlt.');
	const price = input.free ? null : input.priceCents;
	if (price != null && (price < 0 || price > 99_999)) error(400, 'Ungültiger Preis.');
	const values = { name, free: input.free, priceCents: price, available: input.available };
	try {
		const [row] = id
			? await db.update(drinks).set(values).where(eq(drinks.id, id)).returning({ id: drinks.id })
			: await db
					.insert(drinks)
					.values({ ...values, eventId })
					.returning({ id: drinks.id });
		return row.id;
	} catch (e) {
		if ((e as { cause?: { code?: string } }).cause?.code === '23505')
			error(400, `„${name}“ gibt es schon.`);
		throw e;
	}
}

export async function deleteDrink(id: number): Promise<void> {
	try {
		await db.delete(drinks).where(eq(drinks.id, id));
	} catch (e) {
		// Fremdschlüssel: Striche verschwinden nicht still aus der Abrechnung
		if ((e as { cause?: { code?: string } }).cause?.code === '23503')
			error(400, 'Für diese Sorte gibt es schon Striche. Nimm sie stattdessen aus der Auswahl.');
		throw e;
	}
}

export async function setDrinksClosed(eventId: number, closed: boolean): Promise<void> {
	await db
		.update(events)
		.set({ drinksClosedAt: closed ? new Date() : null })
		.where(eq(events.id, eventId));
}

export async function drinksWorkbook(eventId: number): Promise<ArrayBuffer> {
	const { drinks: list, people: rows } = await drinkList(eventId);
	const workbook = new ExcelJS.Workbook();
	const ws = workbook.addWorksheet('Getränke');
	ws.addRow(['Name', ...list.map((d) => d.name), 'Zu zahlen (€)']);
	const price = (d: Drink) => (d.free ? 0 : d.priceCents == null ? 'fehlt' : d.priceCents / 100);
	ws.addRow(['Preis (€)', ...list.map(price), '']);
	for (const p of rows) {
		const bill = billOf(list, p.counts);
		ws.addRow([
			p.name,
			...list.map((d) => p.counts[d.id] ?? 0),
			bill.missing.length ? 'Preis fehlt' : bill.cents / 100
		]);
	}
	ws.getRow(1).font = { bold: true };
	ws.getColumn(1).width = 28;
	ws.getColumn(list.length + 2).width = 14;
	ws.getColumn(list.length + 2).numFmt = '0.00';
	ws.getRow(2).numFmt = '0.00';
	ws.views = [{ state: 'frozen', xSplit: 1, ySplit: 2 }];
	return workbook.xlsx.writeBuffer() as Promise<ArrayBuffer>;
}
