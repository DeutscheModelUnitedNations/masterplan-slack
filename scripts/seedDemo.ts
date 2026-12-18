// Demo-Veranstaltung mit erfundenen Daten (scripts/demoData.ts) über die API anlegen:
//   bun run db:seed:demo        (gegen den laufenden Dev-Server, als erster Admin aus ADMIN_EMAILS)
// Gibt es DMUN 2089 schon, passiert nichts. Wegräumen: in der App die Veranstaltung löschen.
import { DEMO_PEOPLE, DEMO_YEAR } from './demoData';
import { ADMIN, gql, login, must, type Session } from './devSession';

export async function seedDemo(): Promise<number> {
	const admin = await login(ADMIN);
	const { events } = await must(admin, `{ events { id project year } }`);
	const existing = events.find(
		(e: { project: string; year: number }) => e.project === 'dmun' && e.year === DEMO_YEAR
	);
	if (existing) return existing.id;

	const { createEvent: event } = await must(
		admin,
		`mutation($y: Int!) { createEvent(project: "dmun", year: $y, kind: "konferenz") { id } }`,
		{ y: DEMO_YEAR }
	);
	const e = event.id as number;
	try {
		await fill(admin, e);
	} catch (err) {
		// Halb angelegt hilft niemandem: wieder weg, damit der nächste Lauf neu anfängt.
		await gql(admin, `mutation($id: Int!) { deleteEvent(id: $id) }`, { id: e });
		throw err;
	}
	return e;
}

async function fill(admin: Session, e: number) {
	const ids: number[] = [];
	for (const p of DEMO_PEOPLE)
		ids.push(
			(
				await must(
					admin,
					`mutation($e: Int!, $n: String!, $m: String) { createPerson(eventId: $e, name: $n, email: $m) { id } }`,
					{ e, n: p.name, m: p.email }
				)
			).createPerson.id
		);

	const location = async (name: string) =>
		(
			await must(
				admin,
				`mutation($e: Int!, $n: String!) { createLocation(eventId: $e, name: $n) { id } }`,
				{ e, n: name }
			)
		).createLocation.id as number;
	const hostel = await location('Jugendherberge Lindenhof');
	const hall = await location('Tagungszentrum am See');
	const station = await location('Bahnhof Demostadt');

	for (const [name, members] of [
		['Sekretariat', ids.slice(0, 4)],
		['Presse', ids.slice(4, 8)],
		['Logistik', ids.slice(8, 12)]
	] as const) {
		const { createGroup: g } = await must(
			admin,
			`mutation($e: Int!, $n: String!) { createGroup(eventId: $e, name: $n) { id } }`,
			{ e, n: name }
		);
		for (const p of members)
			await must(
				admin,
				`mutation($g: Int!, $p: Int!) { setGroupMember(groupId: $g, personId: $p, member: true) }`,
				{ g: g.id, p }
			);
	}
	for (const name of ['Bus 1', 'Bus 2'])
		await must(
			admin,
			`mutation($e: Int!, $n: String!) { createVehicle(eventId: $e, name: $n, seats: 8) }`,
			{ e, n: name }
		);

	const everyone = ids.map((id) => ({ id }));
	const item = (day: number, fields: string, people: { id: number; driver?: boolean }[]) =>
		must(
			admin,
			`mutation($d: [Int!]!, $p: [ItemPerson!]) { createItem(dayIds: $d, people: $p, ${fields}) }`,
			{
				d: [day],
				p: people
			}
		);
	const days = [
		['Anreise', `${DEMO_YEAR}-03-09`],
		['Sitzungstag', `${DEMO_YEAR}-03-10`],
		['Abreise', `${DEMO_YEAR}-03-11`]
	];
	for (const [i, [label, date]] of days.entries()) {
		const { createDay: day } = await must(
			admin,
			`mutation($e: Int!, $l: String!, $d: String) { createDay(eventId: $e, label: $l, date: $d) { id } }`,
			{ e, l: label, d: date }
		);
		await item(
			day.id,
			`title: "Frühstück", time: "07:30", endTime: "08:30", locationId: ${hostel}`,
			everyone
		);
		await item(
			day.id,
			`title: "Shuttle zum Tagungszentrum", time: "08:45", endTime: "09:05", fromLocationId: ${hostel}, locationId: ${hall}`,
			[{ id: ids[8], driver: true }, ...ids.slice(0, 8).map((id) => ({ id }))]
		);
		await item(
			day.id,
			`title: "Plenum", time: "09:15", endTime: "12:30", locationId: ${hall}`,
			ids.slice(0, 12).map((id) => ({ id }))
		);
		await item(
			day.id,
			`title: "Pressearbeit", time: "13:30", timeNote: "nach dem Mittagessen", locationId: ${hall}`,
			ids.slice(4, 8).map((id) => ({ id }))
		);
		if (i === 0)
			await item(
				day.id,
				`title: "Abholung am Bahnhof", time: "15:00", fromLocationId: ${station}, locationId: ${hostel}`,
				[{ id: ids[9], driver: true }, ...ids.slice(12, 18).map((id) => ({ id }))]
			);
	}
	// Planungsmodus aus, damit „Mein Plan“ und der Versand die Tage zeigen.
	const { days: made } = await must(admin, `query($e: Int!) { days(eventId: $e) { id } }`, { e });
	for (const d of made)
		await must(admin, `mutation($id: Int!) { setDayPlanning(id: $id, planning: false) }`, {
			id: d.id
		});
}

if (import.meta.main) {
	const id = await seedDemo();
	console.log(`Demo-Veranstaltung DMUN ${DEMO_YEAR}: event=${id}`);
}
