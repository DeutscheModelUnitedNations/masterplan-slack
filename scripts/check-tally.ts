// Prüft die Getränkeliste gegen die laufende App: wer darf was, Schließen, Zusammenführen, Papierkorb.
//   bun --env-file=.env.oidc scripts/check-tally.ts
// Legt eigene Testdaten im Jahrgang 2094 an und räumt danach auf.
import { ADMIN, BASE, check, failed, gql, login, must, request, type Session } from './devSession';
import type { DrinkList, MyDrinks } from '../src/lib/drinks';

const admin = await login(ADMIN);
let eventId = 0;
const refused = async (s: Session, query: string, variables = {}) =>
	!!(await gql(s, query, variables)).errors;
const add = (s: Session, drinkId: number, personId?: number) =>
	gql(s, `mutation($d: Int!, $p: Int) { addDrinkStroke(drinkId: $d, personId: $p) }`, {
		d: drinkId,
		p: personId
	});
const UNDO = `mutation($id: Int!) { removeDrinkStroke(id: $id) }`;
const mine = async (s: Session) =>
	(await must(s, `query($e: Int!) { myDrinks(eventId: $e) }`, { e: eventId }))
		.myDrinks as MyDrinks | null;
const list = async () =>
	(await must(admin, `query($e: Int!) { drinkList(eventId: $e) }`, { e: eventId }))
		.drinkList as DrinkList;
const save = (s: Session, name: string, more = '') =>
	gql(
		s,
		`mutation($e: Int!, $n: String!) { saveDrink(eventId: $e, name: $n, free: false, available: true ${more}) }`,
		{ e: eventId, n: name }
	);

let deleted = false;
let otherId = 0;
let vbtId = 0;
let roleId = 0;
try {
	eventId = (
		await must(
			admin,
			`mutation { createEvent(project: "dmun", year: 2094, kind: "konferenz") { id } }`
		)
	).createEvent.id;
	const person = async (name: string, email: string | null) =>
		(
			await must(
				admin,
				`mutation($e: Int!, $n: String!, $m: String) { createPerson(eventId: $e, name: $n, email: $m) { id } }`,
				{ e: eventId, n: name, m: email }
			)
		).createPerson.id as number;
	const a = await person('Check Anton', 'check.anton@example.invalid');
	const b = await person('Check Berta', 'check.berta@example.invalid');
	const c = await person('Check Doppelt', null);
	const [anton, berta, stranger] = await Promise.all(
		['anton', 'berta', 'fremd'].map((n) => login(`check.${n}@example.invalid`))
	);

	// ---- Ohne Wahl gilt die laufende Veranstaltung, nicht die neueste im Jahrgang ----
	const shown = async () =>
		(await must(anton, `{ mySchedule }`)).mySchedule.match?.eventId as number;
	const today = new Date().toLocaleDateString('sv-SE', { timeZone: 'Europe/Berlin' });
	vbtId = (
		await must(admin, `mutation { createEvent(project: "dmun", year: 2094, kind: "vbt") { id } }`)
	).createEvent.id;
	const addDay = (e: number, date: string) =>
		must(
			admin,
			`mutation($e: Int!, $d: String!) { createDay(eventId: $e, label: "Check", date: $d, planning: false) { id } }`,
			{ e, d: date }
		);
	await addDay(eventId, '2094-03-10');
	check('Mein Plan: die nächste Veranstaltung', (await shown()) === eventId);
	await addDay(vbtId, today);
	check('Mein Plan: die laufende geht vor', (await shown()) === vbtId);
	await must(admin, `mutation($id: Int!) { deleteEvent(id: $id) }`, { id: vbtId });
	vbtId = 0;

	// ---- Sorten: nur mit Recht ----
	check('Sorte anlegen: ohne Recht verweigert', !!(await save(anton, 'Cola')).errors);
	const cola = (await save(admin, 'Cola', ', priceCents: 120')).data.saveDrink as number;
	const beer = (await save(admin, 'Bier')).data.saveDrink as number;
	check('Sorte: doppelter Name abgewiesen', !!(await save(admin, 'Cola')).errors);
	check('Sorte: negativer Preis abgewiesen', !!(await save(admin, 'X', ', priceCents: -1')).errors);
	const manage = `query($e: Int!) { drinkList(eventId: $e) }`;
	check('Abrechnung: ohne Recht verweigert', await refused(anton, manage, { e: eventId }));
	check(
		'Excel: ohne Recht verweigert',
		(await request(anton, `${BASE}/api/drinks?eventId=${eventId}`)).status === 403
	);

	// ---- Recht aus einem anderen Jahrgang: gilt dort, hier nicht ----
	const other = (
		await must(
			admin,
			`mutation { createEvent(project: "munsh", year: 2094, kind: "konferenz") { id editionId } }`
		)
	).createEvent as { id: number; editionId: number };
	otherId = other.id;
	roleId = (
		await must(
			admin,
			`mutation { createRole(name: "Check Getränke", permissions: ["drinks.manage"]) { id } }`
		)
	).createRole.id;
	await must(
		admin,
		`mutation($r: Int!, $ed: Int) { createRoleAssignment(email: "check.wirt@example.invalid", roleId: $r, editionId: $ed) { id } }`,
		{ r: roleId, ed: other.editionId }
	);
	const keeper = await login('check.wirt@example.invalid');
	const take = `mutation($e: Int!, $id: Int!) { saveDrink(eventId: $e, id: $id, name: "Cola", free: true, available: true) }`;
	check(
		'Recht nur im anderen Jahrgang: dort ja',
		!(await refused(keeper, manage, { e: otherId })) &&
			!(await refused(
				keeper,
				`mutation($e: Int!) { saveDrink(eventId: $e, name: "Tee", free: true, available: true) }`,
				{ e: otherId }
			))
	);
	check(
		'Recht nur im anderen Jahrgang: hier weder lesen noch ändern',
		(await refused(keeper, manage, { e: eventId })) &&
			!!(await save(keeper, 'Saft')).errors &&
			(await refused(keeper, `mutation($id: Int!) { deleteDrink(id: $id) }`, { id: beer })) &&
			(await refused(keeper, `mutation($e: Int!) { setDrinksClosed(eventId: $e, closed: true) }`, {
				e: eventId
			})) &&
			(await request(keeper, `${BASE}/api/drinks?eventId=${eventId}`)).status === 403
	);
	check(
		'Fremde Sorte über die eigene Veranstaltung ändern: verweigert',
		await refused(keeper, take, { e: otherId, id: cola })
	);
	const outsider = (
		await must(
			admin,
			`mutation($e: Int!) { createPerson(eventId: $e, name: "Check Fremd") { id } }`,
			{ e: otherId }
		)
	).createPerson.id as number;
	check(
		'Strich für jemanden aus einem anderen Jahrgang: verweigert',
		!!(await add(anton, cola, outsider)).errors
	);

	// ---- Striche ----
	check('Striche: wer nicht eingetragen ist, sieht nichts', (await mine(stranger)) === null);
	check('Striche: wer nicht eingetragen ist, macht keine', !!(await add(stranger, cola)).errors);
	const first = (await add(anton, cola)).data.addDrinkStroke as number;
	const forB = (await add(anton, beer, b)).data.addDrinkStroke as number;
	const seen = await mine(berta);
	check(
		'Strich für andere: die Person sieht, wer es war',
		seen?.mine.length === 1 && seen.mine[0].by === 'Check Anton',
		seen
	);
	check('Namen für andere: ohne E-Mail', !JSON.stringify(seen).includes('@'), seen);
	check('Fremden Strich zurücknehmen: verweigert', await refused(berta, UNDO, { id: first }));
	check('Strich für mich zurücknehmen: geht', !(await refused(berta, UNDO, { id: forB })));
	const again = (await add(anton, beer, b)).data.addDrinkStroke as number;
	check(
		'Strich für andere: wer ihn machte, nimmt ihn zurück',
		!(await refused(anton, UNDO, { id: again }))
	);
	await Promise.all(Array.from({ length: 5 }, () => add(berta, cola)));
	check('Gleichzeitige Striche zählen alle', (await mine(berta))?.mine.length === 5);

	// ---- Sorte mit Strichen, nicht auswählbar ----
	check(
		'Sorte mit Strichen löschen: abgewiesen',
		await refused(admin, `mutation($id: Int!) { deleteDrink(id: $id) }`, { id: cola })
	);
	await must(
		admin,
		`mutation($e: Int!, $id: Int!) { saveDrink(eventId: $e, id: $id, name: "Bier", free: false, available: false) }`,
		{ e: eventId, id: beer }
	);
	check('Nicht auswählbare Sorte: kein Strich', !!(await add(anton, beer)).errors);

	// ---- Als andere Person ----
	const boss = await login(ADMIN);
	await request(boss, `${BASE}/api/impersonation`, {
		method: 'POST',
		headers: { 'content-type': 'application/json' },
		body: JSON.stringify({ personId: a })
	});
	check('Als andere Person angemeldet: sieht die Liste', (await mine(boss))?.mine.length === 1);
	check('Als andere Person angemeldet: macht keine Striche', !!(await add(boss, cola)).errors);

	// ---- Zusammenführen und Papierkorb nehmen die Striche mit ----
	await add(anton, cola, c);
	await must(admin, `mutation($s: Int!, $t: Int!) { mergePerson(id: $s, intoId: $t) }`, {
		s: c,
		t: a
	});
	check('Zusammenführen: Striche gehen über', (await mine(anton))?.mine.length === 2);
	check(
		'Zusammenführen: die alte Person liegt im Papierkorb',
		(await must(admin, `query($e: Int!) { trash(eventId: $e) }`, { e: eventId })).trash.some(
			(t: { label: string }) => t.label === 'Check Doppelt'
		)
	);
	await must(admin, `mutation($id: Int!) { deletePerson(id: $id) }`, { id: b });
	const { trash } = await must(admin, `query($e: Int!) { trash(eventId: $e) }`, { e: eventId });
	const entry = trash.find((t: { label: string }) => t.label === 'Check Berta');
	await must(admin, `mutation($id: Int!, $e: Int!) { restoreFromTrash(id: $id, eventId: $e) }`, {
		id: entry.id,
		e: eventId
	});
	check('Papierkorb: Striche kommen zurück', (await mine(berta))?.mine.length === 5);

	// ---- Schließen und Abrechnung ----
	const close = (closed: boolean) =>
		`mutation($e: Int!) { setDrinksClosed(eventId: $e, closed: ${closed}) }`;
	check('Schließen: ohne Recht verweigert', await refused(anton, close(true), { e: eventId }));
	await must(admin, close(true), { e: eventId });
	check('Geschlossen: kein neuer Strich', !!(await add(anton, cola)).errors);
	check('Geschlossen: kein Zurücknehmen', await refused(anton, UNDO, { id: first }));
	check(
		'Geschlossen: Preis lässt sich noch ändern',
		!(await refused(
			admin,
			`mutation($e: Int!, $id: Int!) { saveDrink(eventId: $e, id: $id, name: "Cola", free: false, priceCents: 130, available: true) }`,
			{ e: eventId, id: cola }
		))
	);
	const { people } = await list();
	check(
		'Abrechnung: Zahl je Person',
		people.find((p) => p.id === a)?.counts[cola] === 2 &&
			people.find((p) => p.id === b)?.counts[cola] === 5,
		people
	);
	const xlsx = await request(admin, `${BASE}/api/drinks?eventId=${eventId}`);
	check('Excel: Datei kommt', xlsx.status === 200 && (await xlsx.arrayBuffer()).byteLength > 2000);
	await must(admin, `mutation($id: Int!) { deleteEvent(id: $id) }`, { id: eventId });
	deleted = true;
	check('Veranstaltung samt Strichen löschen', true);
} finally {
	if (eventId && !deleted)
		await gql(admin, `mutation($id: Int!) { deleteEvent(id: $id) }`, { id: eventId });
	if (vbtId) await gql(admin, `mutation($id: Int!) { deleteEvent(id: $id) }`, { id: vbtId });
	if (otherId) await gql(admin, `mutation($id: Int!) { deleteEvent(id: $id) }`, { id: otherId });
	if (roleId) await gql(admin, `mutation($id: Int!) { deleteRole(id: $id) }`, { id: roleId });
}
console.log(failed() ? `\n${failed()} Prüfung(en) fehlgeschlagen` : '\nalle Prüfungen ok');
process.exit(failed() ? 1 : 0);
