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

// Zeigt möglichst jede Funktion einmal: Unterorte mit Adresse und Karte, Orte und Gruppen mit
// Reichweite, Fahrzeuge an Fahrten, eine aufgeteilte Fahrt, Hinweis, Team-Info, Anwesenheit,
// Tagesstarts und jemand, der nicht fahren kann. Am Sitzungstag steckt je Warnungsart ein Fall, zum
// Ausprobieren von „Lösen“, „Öffnen“ und Stummschalten; Anreise und Abreise bleiben übersichtlich. Alles erfunden; Koordinaten irgendwo auf dem Land.
async function fill(admin: Session, e: number) {
	const ids: number[] = [];
	for (const [i, p] of DEMO_PEOPLE.entries())
		ids.push(
			(
				await must(
					admin,
					`mutation($e: Int!, $n: String!, $m: String, $x: Boolean) { createPerson(eventId: $e, name: $n, email: $m, noDriving: $x) { id } }`,
					// Hugo Holunder kann/will nicht fahren
					{ e, n: p.name, m: p.email, x: i === 17 }
				)
			).createPerson.id
		);
	// Die Anreisenden mit der Abholung sind erst ab 14:30 am ersten Tag da.
	await must(
		admin,
		`mutation($p: [Int!]!, $e: Int!, $v: JSON!) { setPresences(personIds: $p, eventId: $e, presences: $v) }`,
		{
			p: ids.slice(12, 18),
			e,
			v: [{ from: `${DEMO_YEAR}-03-09 14:30`, to: `${DEMO_YEAR}-03-11 18:00` }]
		}
	);

	// Wim Wacholder ist am Sitzungstag nachmittags kurz weg.
	await must(
		admin,
		`mutation($p: [Int!]!, $e: Int!, $v: JSON!) { setPresences(personIds: $p, eventId: $e, presences: $v) }`,
		{
			p: [ids[19]],
			e,
			v: [
				{ from: `${DEMO_YEAR}-03-09 00:00`, to: `${DEMO_YEAR}-03-10 13:00` },
				{ from: `${DEMO_YEAR}-03-10 16:00`, to: `${DEMO_YEAR}-03-12 00:00` }
			]
		}
	);

	const location = async (
		name: string,
		extra: { lat?: number; lng?: number; address?: string; parentId?: number } = {}
	) => {
		const id = (
			await must(
				admin,
				`mutation($e: Int!, $n: String!, $lat: Float, $lng: Float, $a: String) { createLocation(eventId: $e, name: $n, lat: $lat, lng: $lng, address: $a) { id } }`,
				{ e, n: name, lat: extra.lat, lng: extra.lng, a: extra.address }
			)
		).createLocation.id as number;
		if (extra.parentId)
			await must(admin, `mutation($i: Int!, $p: Int) { setLocationParent(id: $i, parentId: $p) }`, {
				i: id,
				p: extra.parentId
			});
		return id;
	};
	const hostel = await location('Jugendherberge Lindenhof', {
		lat: 48.1203,
		lng: 9.3311,
		address: 'Lindenweg 4, 12345 Demostadt'
	});
	const hall = await location('Tagungszentrum am See', {
		lat: 48.1312,
		lng: 9.3527,
		address: 'Seeufer 1, 12345 Demostadt'
	});
	const plenary = await location('Plenarsaal', { parentId: hall });
	const roomB = await location('Raum Birke', { parentId: hall });
	const station = await location('Bahnhof Demostadt', { lat: 48.1251, lng: 9.3402 });
	// Den Bahnhof gibt es in jedem DMUN-Jahrgang.
	await must(admin, `mutation($i: Int!) { setLocationScope(id: $i, scope: "project") }`, {
		i: station
	});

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
		// Die Logistik gilt für den ganzen Jahrgang (auch VBT und EPL).
		if (name === 'Logistik')
			await must(admin, `mutation($i: Int!) { setGroupScope(id: $i, scope: "year") }`, {
				i: g.id
			});
		for (const p of members)
			await must(
				admin,
				`mutation($g: Int!, $p: Int!) { setGroupMember(groupId: $g, personId: $p, member: true) }`,
				{ g: g.id, p }
			);
	}
	const vehicle = async (name: string, seats: number, plate: string) =>
		(
			await must(
				admin,
				`mutation($e: Int!, $n: String!, $s: Int!, $p: String) { createVehicle(eventId: $e, name: $n, seats: $s, plate: $p, icon: "bus") }`,
				{ e, n: name, s: seats, p: plate }
			)
		).createVehicle as number;
	const bus1 = await vehicle('Bus 1', 9, 'DS-MU 891');
	const bus2 = await vehicle('Bus 2', 8, 'DS-MU 892');
	const { createVehicle: van } = await must(
		admin,
		`mutation($e: Int!) { createVehicle(eventId: $e, name: "Mietwagen", seats: 4, plate: "DS-MU 893", icon: "car", availableFrom: "${DEMO_YEAR}-03-10T16:00") }`,
		{ e }
	);

	const everyone = ids.map((id) => ({ id }));
	const arrivals = new Set(ids.slice(12, 18));
	const item = (
		day: number,
		fields: string,
		people: { id: number; driver?: boolean; responsible?: boolean }[]
	) =>
		must(
			admin,
			`mutation($d: [Int!]!, $p: [ItemPerson!]) { createItem(dayIds: $d, people: $p, ${fields}) }`,
			{
				d: [day],
				p: people
			}
		);
	// Je Warnungsart mindestens ein Fall (check-flows prüft das)
	async function conflicts(day: number) {
		const trip = (title: string, from: number, to: number, car: number, times: string[]) =>
			`title: "${title}", time: "${times[0]}", endTime: "${times[1]}", fromLocationId: ${from}, locationId: ${to}, vehicleId: ${car}`;
		const some = (...n: number[]) => n.map((i) => ({ id: ids[i] }));
		// Ella ist dann im Plenum, an einem anderen Ort; Uwe hat Zeit
		await item(
			day,
			`title: "Presseinterview", time: "11:00", endTime: "11:45", locationId: ${hostel}`,
			some(4, 12)
		);
		// Während des Plenums am selben Ort: gewollt und deshalb stummgeschaltet
		await item(
			day,
			`title: "Absprache der Sitzungsleitung", time: "12:00", endTime: "12:30", locationId: ${plenary}`,
			some(0, 1)
		);
		// Wim ist dann nicht da
		await item(
			day,
			`title: "Getränke auffüllen", time: "14:00", endTime: "15:00", chore: true, needed: 4`,
			some(18, 19)
		);
		// Bus 2 fährt zweimal zugleich; Paul sitzt in zwei Fahrten; den Mietwagen gibt es erst ab 16 Uhr
		await item(day, trip('Fahrt zur Druckerei', hall, station, bus2, ['14:30', '15:00']), [
			{ id: ids[9], driver: true },
			...some(0, 10)
		]);
		await item(day, trip('Materialfahrt', hall, hostel, bus2, ['14:45', '15:15']), [
			{ id: ids[11], driver: true },
			...some(2)
		]);
		await item(day, trip('Einkauf', hall, hostel, van, ['14:45', '15:30']), [
			{ id: ids[8], driver: true },
			...some(10)
		]);
		// Sechs Personen auf vier Plätzen, und Hugo kann/will nicht fahren
		await item(day, trip('Ausflug zum Bahnhof', hostel, station, van, ['17:00', '17:20']), [
			{ id: ids[17], driver: true },
			...some(12, 13, 14, 15, 16)
		]);
		const { lagebild } = await must(
			admin,
			`query($d: Int!) { lagebild(dayId: $d, today: "${DEMO_YEAR}-01-01", minutes: 0) }`,
			{ d: day }
		);
		const wanted = lagebild.warnings.find((w: { text: string }) =>
			w.text.includes('Absprache der Sitzungsleitung')
		);
		await must(
			admin,
			`mutation($e: Int!, $k: String!) { muteWarning(eventId: $e, key: $k, muted: true) }`,
			{ e, k: wanted.key }
		);
		// Für Papierkorb und Verlauf
		const [gone] = (
			await item(day, `title: "Stadtführung", time: "16:00", locationId: ${station}`, some(12, 13))
		).createItem as number[];
		await must(admin, `mutation($i: Int!) { deleteItem(id: $i) }`, { i: gone });
	}
	const days = [
		['Anreise', `${DEMO_YEAR}-03-09`],
		['Sitzungstag', `${DEMO_YEAR}-03-10`],
		['Abreise', `${DEMO_YEAR}-03-11`]
	];
	for (const [i, [label, date]] of days.entries()) {
		const { createDay: day } = await must(
			admin,
			`mutation($e: Int!, $l: String!, $d: String) { createDay(eventId: $e, label: $l, date: $d, planning: false) { id } }`,
			{ e, l: label, d: date }
		);
		await item(
			day.id,
			`title: "Frühstück", time: "07:30", endTime: "08:30", locationId: ${hostel}`,
			i === 0 ? everyone.filter((p) => !arrivals.has(p.id)) : everyone
		);
		await item(
			day.id,
			`title: "Shuttle zum Tagungszentrum", time: "08:45", endTime: "09:05", fromLocationId: ${hostel}, locationId: ${hall}, vehicleId: ${bus1}`,
			[{ id: ids[8], driver: true }, ...ids.slice(0, 8).map((id) => ({ id }))]
		);
		await item(
			day.id,
			`title: "Plenum", time: "09:15", endTime: "12:30", locationId: ${plenary}`,
			ids.slice(0, 12).map((id, n) => ({ id, responsible: n < 2 }))
		);
		await item(
			day.id,
			`title: "Pressearbeit", time: "13:30", timeNote: "nach dem Mittagessen", locationId: ${roomB}, teamInfo: true`,
			ids.slice(4, 8).map((id, n) => ({ id, responsible: n === 0 }))
		);
		if (i === 0) {
			await item(
				day.id,
				`title: "Abholung am Bahnhof", time: "15:00", fromLocationId: ${station}, locationId: ${hostel}, vehicleId: ${bus2}`,
				[{ id: ids[9], driver: true }, ...ids.slice(12, 18).map((id) => ({ id }))]
			);
			// Wer mit der Abholung kommt, beginnt den Tag am Bahnhof.
			await must(
				admin,
				`mutation($d: Int!, $p: [Int!]!, $l: Int) { setDayStarts(dayId: $d, personIds: $p, locationId: $l) }`,
				{ d: day.id, p: [...arrivals], l: station }
			);
		}
		// Aufgaben: am ersten Tag sind andere dran als am zweiten
		await item(
			day.id,
			`title: "Spülen", time: "12:45", endTime: "13:15", chore: true, needed: 3`,
			(i === 2 ? [ids[0]] : ids.slice(8 + i, 11 + i)).map((id) => ({ id }))
		);
		if (i === 1) {
			await item(day.id, `title: "Ballkleidung einpacken", time: "18:00", info: true`, everyone);
			await conflicts(day.id);
		}
		if (i === 2) {
			// Rückfahrt für 16 Personen, auf zwei Busse aufgeteilt
			const riders = ids.slice(0, 16);
			const [trip] = (
				await item(
					day.id,
					`title: "Rückfahrt zum Bahnhof", time: "14:00", endTime: "14:20", fromLocationId: ${hall}, locationId: ${station}, vehicleId: ${bus1}`,
					riders.map((id) => ({ id, driver: id === ids[8] || id === ids[9] }))
				)
			).createItem as number[];
			await must(
				admin,
				`mutation($i: Int!, $p: [SplitPartInput!]!) { splitTrip(itemId: $i, parts: $p) }`,
				{
					i: trip,
					p: [
						{ vehicleId: bus1, personIds: [ids[8], ...ids.slice(0, 8)], driverIds: [ids[8]] },
						{
							vehicleId: bus2,
							personIds: [ids[9], ...ids.slice(10, 16)],
							driverIds: [ids[9]]
						}
					]
				}
			);
		}
	}
	// Getränkeliste: Alma macht eigene Striche, Bruno einen für Alma
	const drink = async (name: string, rest: string) =>
		(
			await must(
				admin,
				`mutation($e: Int!, $n: String!) { saveDrink(eventId: $e, name: $n, available: true, ${rest}) }`,
				{ e, n: name }
			)
		).saveDrink as number;
	const cola = await drink('Cola', 'free: false, priceCents: 120');
	const juice = await drink('Apfelschorle', 'free: false, priceCents: 100');
	const water = await drink('Wasser', 'free: true');
	const [alma, bruno] = await Promise.all(DEMO_PEOPLE.slice(0, 2).map((p) => login(p.email)));
	for (const [who, id, forId] of [
		[alma, cola],
		[alma, cola],
		[alma, water],
		[bruno, juice],
		[bruno, juice, ids[0]]
	] as const)
		await must(who, `mutation($d: Int!, $p: Int) { addDrinkStroke(drinkId: $d, personId: $p) }`, {
			d: id,
			p: forId
		});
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
