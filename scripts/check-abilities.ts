// Prüft die Zugriffsregeln der GraphQL-API gegen den laufenden Dev-Server (bun run dev:oidc):
//   bun --env-file=.env.oidc scripts/check-abilities.ts [http://localhost:8888]
// Legt eigene Testdaten in den Jahrgängen 2091 an (über die API als Global Admin aus ADMIN_EMAILS),
// meldet sich über den Mock-OIDC als verschiedene Nutzer:innen an und räumt danach wieder auf.
// Keine echten Daten nötig, keine werden gelesen.

import {
	ADMIN,
	BASE,
	check,
	failed,
	gql,
	login,
	must,
	request,
	type Session
} from './devSession.ts';

const ids = (rows: { id: number }[] | undefined) =>
	(rows ?? []).map((r) => r.id).sort((a, b) => a - b);

const admin = await login(ADMIN);
const created = { events: [] as number[], roles: [] as number[] };
const event = async (project: string, kind: string) => {
	const { createEvent } = await must(
		admin,
		`mutation($p: String!, $k: String!) { createEvent(project: $p, year: 2091, kind: $k) { id editionId } }`,
		{ p: project, k: kind }
	);
	created.events.push(createEvent.id);
	return createEvent as { id: number; editionId: number };
};
const role = async (name: string, permissions: string[]) => {
	const { createRole } = await must(
		admin,
		`mutation($n: String!, $p: [String!]!) { createRole(name: $n, permissions: $p) { id } }`,
		{ n: name, p: permissions }
	);
	created.roles.push(createRole.id);
	return createRole.id as number;
};
const assign = (email: string, roleId: number, editionId: number | null) =>
	must(
		admin,
		`mutation($e: String!, $r: Int!, $ed: Int) { createRoleAssignment(email: $e, roleId: $r, editionId: $ed) { id } }`,
		{ e: email, r: roleId, ed: editionId }
	);

try {
	// ---- Testdaten: DMUN 2091 (Konferenz + VBT, ein Jahrgang) und MUN-SH 2091 ----
	const dmun = await event('dmun', 'konferenz');
	const dmunVbt = await event('dmun', 'vbt');
	const munsh = await event('munsh', 'konferenz');
	const { createPerson: pDmun } = await must(
		admin,
		`mutation($e: Int!) { createPerson(eventId: $e, name: "Check Person A", email: "check.a@example.invalid") { id } }`,
		{ e: dmun.id }
	);
	// Programmpunkte brauchen mindestens eine Person; diese steht in allen Test-Punkten ohne eigene
	const { createPerson: pFill } = await must(
		admin,
		`mutation($e: Int!) { createPerson(eventId: $e, name: "Check Füllperson") { id } }`,
		{ e: dmun.id }
	);
	// Programmpunkt anlegen: fields als GraphQL-Argumente mit eingesetzten Werten; tryItem für erwartete Fehler
	const tryItem = (dayId: number, fields: string, people = [pFill.id]) =>
		gql(
			admin,
			`mutation($d: [Int!]!, $p: [ItemPerson!]) { createItem(dayIds: $d, people: $p, ${fields}) }`,
			{ d: [dayId], p: people.map((id) => ({ id })) }
		);
	const addItem = async (dayId: number, fields: string, people = [pFill.id]) => {
		const res = await tryItem(dayId, fields, people);
		if (res.errors) throw new Error(`createItem ${fields}: ${res.errors[0].message}`);
		return (res.data!.createItem as number[])[0];
	};
	const { createPerson: pMunsh } = await must(
		admin,
		`mutation($e: Int!) { createPerson(eventId: $e, name: "Check Person B") { id } }`,
		{ e: munsh.id }
	);
	const { createDay: day } = await must(
		admin,
		`mutation($e: Int!) { createDay(eventId: $e, label: "Check-Tag", planning: false) { id } }`,
		{ e: dmun.id }
	);
	const itemId = await addItem(day.id, 'title: "Check-Punkt", time: "09:00"');
	const { createLocation: locYear } = await must(
		admin,
		`mutation($e: Int!) { createLocation(eventId: $e, name: "Check-Ort Jahrgang") { id } }`,
		{ e: dmun.id }
	);
	await must(admin, `mutation($id: Int!) { setLocationScope(id: $id, scope: "year") }`, {
		id: locYear.id
	});
	const { createLocation: locEvent } = await must(
		admin,
		`mutation($e: Int!) { createLocation(eventId: $e, name: "Check-Ort Veranstaltung", address: "  Musterweg 1  ") { id address } }`,
		{ e: dmun.id }
	);
	check('Ort: Adresse wird getrimmt gespeichert', locEvent.address === 'Musterweg 1', locEvent);

	const reader = await role('Check Lesen', [
		'schedule.read',
		'people.read',
		'groups.read',
		'locations.read'
	]);
	const manager = await role('Check Rollenverwaltung', ['roles.manage', 'schedule.read']);
	const planner = await role('Check Planung', ['schedule.edit', 'people.edit']);
	await assign('check.reader@example.invalid', reader, dmun.editionId);
	await assign('check.manager@example.invalid', manager, dmun.editionId);

	// ---- Ohne Rolle: nichts außer „Mein Plan“ ----
	const nobody = await login('check.nobody@example.invalid');
	const n = await gql(
		nobody,
		`query($e: Int!, $d: Int!) { events { id } days(eventId: $e) { id } items(dayId: $d) { id } people(eventId: $e) { id } locations(eventId: $e) { id } groups(eventId: $e) { id } roles { id } roleAssignments { id } }`,
		{ e: dmun.id, d: day.id }
	);
	check(
		'ohne Rolle: sieht keine Daten',
		!n.errors && Object.values(n.data ?? {}).every((v) => Array.isArray(v) && v.length === 0),
		n
	);
	check(
		'ohne Rolle: kann nichts anlegen',
		!!(
			await gql(
				nobody,
				`mutation($e: Int!) { createDay(eventId: $e, label: "x", planning: false) { id } }`,
				{
					e: dmun.id
				}
			)
		).errors
	);

	// ---- Leserolle im Jahrgang DMUN 2091 ----
	const r = await login('check.reader@example.invalid');
	const rEvents = ids((await gql(r, `{ events { id } }`)).data?.events);
	check(
		'Jahrgangsrolle: sieht genau die Veranstaltungen ihres Jahrgangs',
		JSON.stringify(rEvents) === JSON.stringify([dmun.id, dmunVbt.id].sort((a, b) => a - b)),
		rEvents
	);
	const rPeople = await gql(
		r,
		`query($a: Int!, $b: Int!) { a: people(eventId: $a) { id } b: people(eventId: $b) { id } }`,
		{ a: dmunVbt.id, b: munsh.id }
	);
	check(
		'Jahrgangsrolle: Personen des Jahrgangs auch in der VBT',
		ids(rPeople.data?.a).includes(pDmun.id),
		rPeople
	);
	check('Jahrgangsrolle: keine Personen aus MUN-SH', (rPeople.data?.b ?? []).length === 0, rPeople);
	const rLoc = ids(
		(await gql(r, `query($e: Int!) { locations(eventId: $e) { id } }`, { e: dmunVbt.id })).data
			?.locations
	);
	check('Ort mit Reichweite Jahrgang ist in der VBT sichtbar', rLoc.includes(locYear.id), rLoc);
	check(
		'Ort nur für die Veranstaltung ist in der VBT nicht sichtbar',
		!rLoc.includes(locEvent.id),
		rLoc
	);
	check(
		'Leserolle: kann keine Person anlegen',
		!!(
			await gql(r, `mutation($e: Int!) { createPerson(eventId: $e, name: "x") { id } }`, {
				e: dmun.id
			})
		).errors
	);
	check(
		'Leserolle: sieht keine Rollen',
		((await gql(r, `{ roles { id } }`)).data?.roles ?? []).length === 0
	);

	// ---- Anwesenheit: Orga mit people.edit oder die Person selbst ----
	{
		const own = await login('check.a@example.invalid');
		const { createPerson: pOther } = await must(
			admin,
			`mutation($e: Int!) { createPerson(eventId: $e, name: "Check Person Anwesend") { id } }`,
			{ e: dmun.id }
		);
		const stay = [{ from: '2091-03-13 14:00', to: '2091-03-16 00:00' }];
		const set = (s: Session, personIds: number[], presences: unknown = stay, e = dmun.id) =>
			gql(
				s,
				`mutation($p: [Int!]!, $e: Int!, $v: JSON!) { setPresences(personIds: $p, eventId: $e, presences: $v) }`,
				{ p: personIds, e, v: presences }
			);
		check('Anwesenheit: die eigene setzen geht', !(await set(own, [pDmun.id])).errors);
		const mine = await gql(own, `{ mySchedule }`);
		check(
			'Anwesenheit: steht in „Mein Plan“',
			mine.data?.mySchedule?.match?.presences
				?.map((x: { from: string; to: string }) => x.from + x.to)
				.join() === stay.map((x) => x.from + x.to).join(),
			mine
		);
		check(
			'Anwesenheit: fremde (auch zusammen mit der eigenen) wird verweigert',
			!!(await set(own, [pOther.id])).errors && !!(await set(own, [pDmun.id, pOther.id])).errors
		);
		check(
			'Anwesenheit: Leserolle und Fremde werden verweigert',
			!!(await set(r, [pDmun.id])).errors && !!(await set(nobody, [pDmun.id])).errors
		);
		check(
			'Anwesenheit: Orga setzt mehrere, aber nicht über Jahrgänge hinweg',
			!(await set(admin, [pDmun.id, pOther.id])).errors &&
				!!(await set(admin, [pDmun.id, pMunsh.id])).errors
		);
		const vbt = await gql(admin, `query($e: Int!) { people(eventId: $e) { id presences } }`, {
			e: dmunVbt.id
		});
		const raw = vbt.data?.people?.find((x: { id: number }) => x.id === pDmun.id)?.presences ?? {};
		check(
			'Anwesenheit: gilt nur in ihrer Veranstaltung',
			Object.keys(raw).join() === String(dmun.id) && raw[dmun.id]?.length === 1,
			raw
		);
		check(
			'Anwesenheit: in fremder Veranstaltung verweigert',
			!!(await set(admin, [pDmun.id], stay, munsh.id)).errors &&
				!!(await set(own, [pDmun.id], stay, munsh.id)).errors
		);
		check(
			'Anwesenheit: Ende vor Beginn wird abgelehnt',
			!!(await set(admin, [pDmun.id], [{ from: '2091-03-16 00:00', to: '2091-03-13 14:00' }]))
				.errors
		);
		await must(
			admin,
			`mutation($p: [Int!]!, $e: Int!) { setPresences(personIds: $p, eventId: $e, presences: []) }`,
			{ p: [pDmun.id, pOther.id], e: dmun.id }
		);
	}

	// ---- Kalender-Abo: nur die eigene Person, Link ohne Login ----
	{
		const own = await login('check.a@example.invalid');
		const { createDay: cDay } = await must(
			admin,
			`mutation($e: Int!) { createDay(eventId: $e, label: "Check-Kalendertag", date: "2091-03-13", planning: false) { id } }`,
			{ e: dmun.id }
		);
		await addItem(cDay.id, 'title: "Check-Kalenderpunkt", time: "10:00", teamInfo: true', [
			pDmun.id
		]);
		const link = async (s: Session) =>
			(await gql(s, `mutation($e: Int!) { createCalendarLink(eventId: $e) }`, { e: dmun.id })).data
				?.createCalendarLink as string | undefined;
		const feed = (path: string) => fetch(`${BASE}${path}`, { redirect: 'manual' });
		const first = await link(own);
		const res = first ? await feed(first) : null;
		const body = res ? await res.text() : '';
		check(
			'Kalender: eigener Link liefert den Plan ohne Login',
			res?.status === 200 &&
				res.headers.get('content-type')?.startsWith('text/calendar') === true &&
				body.includes('Check-Kalenderpunkt'),
			res?.status
		);
		check('Kalender: keine E-Mails im Kalender', !body.includes('@example'));
		check('Kalender: ohne eigene Person kein Link', !(await link(nobody)) && !(await link(r)));
		const second = await link(own);
		check(
			'Kalender: neuer Link macht den alten ungültig',
			(await feed(first!)).status === 404 && (await feed(second!)).status === 200
		);
		check(
			'Kalender: erfundener Link gibt 404',
			(await feed('/kalender/' + 'A'.repeat(43) + '.ics')).status === 404 &&
				(await feed('/kalender/x.ics')).status === 404
		);
		await must(
			admin,
			`mutation($id: Int!) { updatePerson(id: $id, name: "Check Person A", email: "check.a2@example.invalid") }`,
			{ id: pDmun.id }
		);
		check('Kalender: andere E-Mail macht den Link ungültig', (await feed(second!)).status === 404);
		await must(
			admin,
			`mutation($id: Int!) { updatePerson(id: $id, name: "Check Person A", email: "check.a@example.invalid") }`,
			{ id: pDmun.id }
		);
		check(
			'Kalender: bleibt ungültig, auch mit der alten E-Mail zurück',
			(await feed(second!)).status === 404
		);
		const third = await link(own);
		await gql(own, `mutation($e: Int!) { deleteCalendarLink(eventId: $e) }`, { e: dmun.id });
		check('Kalender: Abo beenden', (await feed(third!)).status === 404);
		await must(admin, `mutation($id: Int!) { deleteDay(id: $id) }`, { id: cDay.id });
	}

	// ---- Rollenverwaltung nur für einen Jahrgang: Weitergabe gedeckelt ----
	const m = await login('check.manager@example.invalid');
	const grant = (roleId: number, editionId: number | null) =>
		gql(
			m,
			`mutation($e: String!, $r: Int!, $ed: Int) { createRoleAssignment(email: $e, roleId: $r, editionId: $ed) { id } }`,
			{ e: 'check.other@example.invalid', r: roleId, ed: editionId }
		);
	check(
		'Deckel: Rolle mit Rechten, die man nicht hat, wird verweigert',
		!!(await grant(planner, dmun.editionId)).errors
	);
	check(
		'Deckel: Zuweisung für alle Veranstaltungen wird verweigert',
		!!(await grant(manager, null)).errors
	);
	check(
		'Deckel: Zuweisung in einem fremden Jahrgang wird verweigert',
		!!(await grant(manager, munsh.editionId)).errors
	);
	const own = await grant(manager, dmun.editionId);
	check('Deckel: eigene Rechte im eigenen Jahrgang weitergeben geht', !own.errors, own);
	const { createRoleAssignment: big } = await assign(
		'check.other@example.invalid',
		planner,
		dmun.editionId
	);
	const revoke = (id: number) =>
		gql(m, `mutation($id: Int!) { deleteRoleAssignment(id: $id) }`, { id });
	check(
		'Deckel: Zuweisung mit Rechten, die man nicht hat, entziehen wird verweigert',
		!!(await revoke(big.id)).errors
	);
	check(
		'Deckel: eigene Rechte wieder entziehen geht',
		!(await revoke(own.data!.createRoleAssignment.id)).errors
	);
	check(
		'Rollenverwaltung im Jahrgang: neue Rolle anlegen wird verweigert',
		!!(await gql(m, `mutation { createRole(name: "Check X", permissions: []) { id } }`)).errors
	);
	const mAssignments =
		(await gql(m, `{ roleAssignments { email editionId } }`)).data?.roleAssignments ?? [];
	check(
		'Rollenverwaltung im Jahrgang: sieht nur Zuweisungen ihres Jahrgangs',
		mAssignments.length > 0 &&
			mAssignments.every((a: { editionId: number | null }) => a.editionId === dmun.editionId),
		mAssignments
	);

	// ---- Verschachtelte Orte ----
	const parent = (id: number, parentId: number | null) =>
		gql(admin, `mutation($id: Int!, $p: Int) { setLocationParent(id: $id, parentId: $p) }`, {
			id,
			p: parentId
		});
	check('Ort in Ort mit weiterer Reichweite geht', !(await parent(locEvent.id, locYear.id)).errors);
	check('Zyklus wird verweigert', !!(await parent(locYear.id, locEvent.id)).errors);
	check('Ort in sich selbst wird verweigert', !!(await parent(locYear.id, locYear.id)).errors);
	check(
		'Unterort weiter sichtbar als Eltern-Ort wird verweigert',
		!!(
			await gql(admin, `mutation($id: Int!) { setLocationScope(id: $id, scope: "project") }`, {
				id: locEvent.id
			})
		).errors
	);
	const { createLocation: locVbt } = await must(
		admin,
		`mutation($e: Int!) { createLocation(eventId: $e, name: "Check-Ort VBT") { id } }`,
		{ e: dmunVbt.id }
	);
	check('VBT-Ort in Jahrgangs-Ort geht', !(await parent(locVbt.id, locYear.id)).errors);
	check(
		'Eltern-Ort einengen, den ein Unterort der VBT braucht, wird verweigert',
		!!(
			await gql(admin, `mutation($id: Int!) { setLocationScope(id: $id, scope: "event") }`, {
				id: locYear.id
			})
		).errors
	);
	check(
		'VBT-Ort in einem Ort nur der Konferenz wird verweigert',
		!!(await parent(locVbt.id, locEvent.id)).errors
	);
	await must(
		admin,
		`mutation($i: Int!, $d: Int!, $l: Int) { updateItem(id: $i, dayId: $d, title: "Check-Punkt", time: "09:00", locationId: $l) }`,
		{ i: itemId, d: day.id, l: locEvent.id }
	);

	// ---- „Mein Plan“: nur über die exakt hinterlegte E-Mail, ohne Rolle ----
	await must(
		admin,
		`mutation($i: Int!, $p: Int!) { setAssignment(itemId: $i, personId: $p, assigned: true) }`,
		{ i: itemId, p: pDmun.id }
	);
	const mine = (await gql(await login('check.a@example.invalid'), `{ mySchedule }`)).data
		?.mySchedule;
	check(
		'Mein Plan: Person sieht ihren Plan',
		mine?.match?.name === 'Check Person A' && mine.days?.[0]?.items?.[0]?.title === 'Check-Punkt',
		mine
	);
	check(
		'Mein Plan: Ort mit vollem Pfad',
		mine?.days?.[0]?.items?.[0]?.locationLabel === 'Check-Ort Jahrgang › Check-Ort Veranstaltung',
		mine?.days?.[0]?.items?.[0]
	);
	check(
		'Mein Plan: alle Veranstaltungen ihres Jahrgangs, keine fremden',
		JSON.stringify(ids(mine?.events)) ===
			JSON.stringify([dmun.id, dmunVbt.id].sort((a, b) => a - b)),
		mine?.events
	);
	const notMine = (await gql(await login('check.a.other@example.invalid'), `{ mySchedule }`)).data
		?.mySchedule;
	check(
		'Mein Plan: ähnliche E-Mail sieht nichts',
		notMine?.match === null && notMine.days.length === 0,
		notMine
	);

	// ---- „Mein Plan“ einer anderen Person: nur mit eigenem Recht, nur im Jahrgang, nur lesen ----
	{
		await assign(
			'check.plan@example.invalid',
			await role('Check Plan ansehen', ['people.plan']),
			dmun.editionId
		);
		const viewer = await login('check.plan@example.invalid');
		const plan = (s: Session, personId: number, eventId: number) =>
			gql(s, `query($p: Int!, $e: Int!) { personSchedule(personId: $p, eventId: $e) }`, {
				p: personId,
				e: eventId
			});
		const seen = (await plan(viewer, pDmun.id, dmun.id)).data?.personSchedule;
		check(
			'Fremder Plan: gleiche Punkte wie die Person selbst',
			!!seen?.days?.length && JSON.stringify(seen.days) === JSON.stringify(mine?.days),
			seen
		);
		check(
			'Fremder Plan: ohne Kalender-Abo und Anwesenheit',
			seen?.calendar === null && seen?.match?.presences?.length === 0,
			seen
		);
		check(
			'Fremder Plan: Leserolle reicht nicht',
			!!(await plan(r, pDmun.id, dmun.id)).errors &&
				!!(await plan(await login('check.a.other@example.invalid'), pDmun.id, dmun.id)).errors
		);
		check(
			'Fremder Plan: anderer Jahrgang gesperrt',
			!!(await plan(viewer, pDmun.id, munsh.id)).errors
		);
		check(
			'Fremder Plan: Person muss im Jahrgang stehen',
			!!(await plan(admin, pDmun.id, munsh.id)).errors
		);
	}

	// ---- „Mein Plan“: Namen der anderen nur bei Team-Info ----
	const { createPerson: pTeam } = await must(
		admin,
		`mutation($e: Int!) { createPerson(eventId: $e, name: "Check Team-Person") { id } }`,
		{ e: dmun.id }
	);
	const teamItem = async (teamInfo: boolean) => {
		const id = await addItem(day.id, `title: "Check-Team", time: "07:00", teamInfo: ${teamInfo}`, [
			pDmun.id
		]);
		for (const p of [pDmun.id, pTeam.id])
			await must(
				admin,
				`mutation($i: Int!, $p: Int!) { setAssignment(itemId: $i, personId: $p, assigned: true) }`,
				{ i: id, p }
			);
		const plan = (await gql(await login('check.a@example.invalid'), `{ mySchedule }`)).data
			?.mySchedule;
		await must(admin, `mutation($i: Int!) { deleteItem(id: $i) }`, { i: id });
		return {
			item: plan?.days?.[0]?.items?.find((i: { id: number }) => i.id === id),
			leaks: JSON.stringify(plan).includes('Check Team-Person')
		};
	};
	const withTeam = await teamItem(true);
	check(
		'Mein Plan: Team-Info nennt die anderen, nicht einen selbst',
		JSON.stringify(withTeam.item?.team) === '["Check Team-Person"]',
		withTeam
	);
	const noTeam = await teamItem(false);
	check('Mein Plan: ohne Team-Info keine Namen', !!noTeam.item && !noTeam.leaks, noTeam);
	await must(admin, `mutation($p: Int!) { deletePerson(id: $p) }`, { p: pTeam.id });

	// ---- Shuttles ----
	check(
		'Programmpunkt ohne Person wird verweigert',
		!!(await tryItem(day.id, 'title: "x"', [])).errors &&
			!!(
				await gql(
					admin,
					`mutation($i: Int!, $d: Int!) { updateItem(id: $i, dayId: $d, title: "Check-Punkt", people: []) }`,
					{ i: itemId, d: day.id }
				)
			).errors
	);
	check(
		'Shuttle ohne Ziel wird verweigert',
		!!(await tryItem(day.id, `title: "x", fromLocationId: ${locYear.id}`)).errors
	);
	const { createLocation: locMunsh } = await must(
		admin,
		`mutation($e: Int!) { createLocation(eventId: $e, name: "Check-Ort MUN-SH") { id } }`,
		{ e: munsh.id }
	);
	check(
		'Shuttle-Start aus fremder Veranstaltung wird verweigert',
		!!(
			await tryItem(day.id, `title: "x", fromLocationId: ${locMunsh.id}, locationId: ${locYear.id}`)
		).errors
	);
	const shuttle = await addItem(
		day.id,
		`title: "Check-Shuttle", time: "08:00", fromLocationId: ${locYear.id}, locationId: ${locEvent.id}`,
		[pDmun.id]
	);
	await must(
		admin,
		`mutation($i: Int!, $p: Int!) { setAssignment(itemId: $i, personId: $p, assigned: true, driver: true) }`,
		{ i: shuttle, p: pDmun.id }
	);
	await must(
		admin,
		`mutation($i: Int!, $p: Int!) { setAssignment(itemId: $i, personId: $p, assigned: true) }`,
		{ i: shuttle, p: pDmun.id }
	);
	const sItems = (
		await must(
			admin,
			`query($d: Int!) { items(dayId: $d) { id fromLocationId assignments { personId driver } } }`,
			{ d: day.id }
		)
	).items;
	const sRow = sItems.find((i: { id: number }) => i.id === shuttle);
	check(
		'Fahrer-Markierung bleibt bei erneutem Zuordnen ohne driver',
		sRow?.fromLocationId === locYear.id && sRow.assignments[0]?.driver === true,
		sRow
	);
	const sMine = (await gql(await login('check.a@example.invalid'), `{ mySchedule }`)).data
		?.mySchedule;
	check(
		'Mein Plan: Shuttle nennt, wer fährt',
		JSON.stringify(
			sMine?.days?.[0]?.items?.find((i: { id: number }) => i.id === shuttle)?.drivers
		) === '["Check Person A"]',
		sMine
	);
	const sLabel = sMine?.days?.[0]?.items?.find(
		(i: { id: number }) => i.id === shuttle
	)?.locationLabel;
	check(
		'Mein Plan: Shuttle als „Start → Ziel“',
		sLabel === 'Check-Ort Jahrgang → Check-Ort Jahrgang › Check-Ort Veranstaltung',
		sLabel
	);

	// ---- Startorte pro Tag ----
	const shuttleRole = await role('Check Shuttles', ['shuttles.edit']);
	await assign('check.shuttles@example.invalid', shuttleRole, dmun.editionId);
	const sh = await login('check.shuttles@example.invalid');
	const setStart = (s: typeof sh, personIds: number[], locationId: number) =>
		gql(
			s,
			`mutation($d: Int!, $p: [Int!]!, $l: Int) { setDayStarts(dayId: $d, personIds: $p, locationId: $l) }`,
			{ d: day.id, p: personIds, l: locationId }
		);
	check(
		'Shuttle-Rolle: Startort setzen geht',
		!(await setStart(sh, [pDmun.id], locYear.id)).errors
	);
	check(
		'Startort für Person aus fremdem Jahrgang wird verweigert',
		!!(await setStart(sh, [pMunsh.id], locYear.id)).errors
	);
	check(
		'Leserolle ohne Shuttles: Startort setzen wird verweigert',
		!!(await setStart(r, [pDmun.id], locYear.id)).errors
	);
	const starts = (
		await gql(
			sh,
			`query($d: Int!, $e: Int!) { dayStarts(dayId: $d) { personId locationId } people(eventId: $e) { id } }`,
			{ d: day.id, e: dmun.id }
		)
	).data;
	check(
		'Shuttle-Rolle: sieht Startorte und Personenliste',
		starts?.dayStarts?.[0]?.locationId === locYear.id && ids(starts.people).includes(pDmun.id),
		starts
	);
	check(
		'Leserolle ohne Shuttles: sieht keine Startorte',
		(
			(await gql(r, `query($d: Int!) { dayStarts(dayId: $d) { id } }`, { d: day.id })).data
				?.dayStarts ?? []
		).length === 0
	);
	// ---- Fahrzeuge ----
	{
		const make = (s: typeof sh, e = dmun.id) =>
			gql(s, `mutation($e: Int!) { createVehicle(eventId: $e, name: "Check-Bus", seats: 2) }`, {
				e
			});
		const made = await make(sh);
		const bus = made.data?.createVehicle;
		check(
			'Fahrzeug: Shuttle-Rolle legt an, Leserolle und fremde Veranstaltung nicht',
			!!bus && !!(await make(r)).errors && !!(await make(sh, munsh.id)).errors,
			made
		);
		await assign('check.plan@example.invalid', planner, dmun.editionId);
		const pl = await login('check.plan@example.invalid');
		const byPlanner = (await make(pl)).data?.createVehicle;
		check(
			'Fahrzeug: wer plant, legt auch an, ändert aber nicht',
			!!byPlanner &&
				!!(await gql(pl, `mutation($i: Int!) { deleteVehicle(id: $i) }`, { i: byPlanner })).errors
		);
		check(
			'Fahrzeug: Leserolle sieht es, Fremde nicht',
			ids(
				(await gql(r, `query($e: Int!) { vehicles(eventId: $e) { id } }`, { e: dmun.id })).data
					?.vehicles
			).includes(bus) &&
				(
					(await gql(nobody, `query($e: Int!) { vehicles(eventId: $e) { id } }`, { e: dmun.id }))
						.data?.vehicles ?? []
				).length === 0
		);
		const upd = (from: string | null, until: string | null) =>
			gql(
				sh,
				`mutation($i: Int!, $f: String, $u: String) { updateVehicle(id: $i, name: "Check-Bus", seats: 2, availableFrom: $f, availableUntil: $u) }`,
				{ i: bus, f: from, u: until }
			);
		check(
			'Mietzeitraum: gültig geht, falsches Format und bis vor ab nicht',
			!(await upd('2091-03-09T10:00', '2091-03-16T12:00')).errors &&
				!!(await upd('09.03.2091', null)).errors &&
				!!(await upd('2091-03-16T12:00', '2091-03-09T10:00')).errors
		);
		check(
			'Fahrzeug: 0 Plätze wird abgelehnt, Leserolle darf nicht ändern',
			!!(
				await gql(sh, `mutation($i: Int!) { updateVehicle(id: $i, name: "x", seats: 0) }`, {
					i: bus
				})
			).errors &&
				!!(await gql(r, `mutation($i: Int!) { deleteVehicle(id: $i) }`, { i: bus })).errors
		);
		const { createDay: day2Split } = await must(
			admin,
			`mutation($e: Int!) { createDay(eventId: $e, label: "Check-Split-Tag", planning: false) { id } }`,
			{ e: dmun.id }
		);
		const { createEvent: other } = await must(
			admin,
			`mutation { createEvent(project: "munbw", year: 2091, kind: "vbt") { id } }`
		);
		created.events.push(other.id);
		const { createVehicle: foreign } = await must(
			admin,
			`mutation($e: Int!) { createVehicle(eventId: $e, name: "Fremd", seats: 3) }`,
			{ e: other.id }
		);
		const useVehicle = (v: number) =>
			tryItem(
				day.id,
				`title: "Check-Fahrt", time: "11:00", fromLocationId: ${locYear.id}, locationId: ${locEvent.id}, vehicleId: ${v}`
			);
		check(
			'Fahrzeug: im Programmpunkt nur aus derselben Veranstaltung',
			!(await useVehicle(bus)).errors && !!(await useVehicle(foreign)).errors
		);
		check(
			'Aufteilen: Leserolle darf nicht',
			!!(await gql(r, `mutation($i: Int!) { splitTrip(itemId: $i, parts: []) }`, { i: itemId }))
				.errors
		);
		check(
			'Übernehmen: Leserolle darf nicht',
			!!(
				await gql(r, `mutation($i: Int!) { syncSplit(itemId: $i, fields: ["title"], shift: 0) }`, {
					i: itemId
				})
			).errors
		);
		check(
			'Leerfahrt-Entwurf: Leserolle darf nicht',
			!!(await gql(r, `query($i: Int!) { transferDraft(itemId: $i) }`, { i: itemId })).errors
		);
		// Aufteilen auf zwei Fahrzeuge; Übernehmen der Uhrzeit nicht über Mitternacht; Löschen nummeriert neu
		{
			const { createPerson: p2 } = await must(
				admin,
				`mutation($e: Int!) { createPerson(eventId: $e, name: "Check Füllperson 2") { id } }`,
				{ e: dmun.id }
			);
			const trip = await addItem(
				day2Split.id,
				`title: "Check-Split", time: "23:30", endTime: "23:50", fromLocationId: ${locYear.id}, locationId: ${locEvent.id}, vehicleId: ${bus}`,
				[pFill.id, p2.id]
			);
			// Ein Stand mit beiden Personen im Verlauf, von vor dem Aufteilen
			await must(
				admin,
				`mutation($i: Int!, $d: Int!) { updateItem(id: $i, dayId: $d, title: "Check-Split", time: "23:30", endTime: "23:50", timeNote: "pünktlich", fromLocationId: ${locYear.id}, locationId: ${locEvent.id}, vehicleId: ${bus}) }`,
				{ i: trip, d: day2Split.id }
			);
			const parts = [
				{ vehicleId: bus, personIds: [pFill.id], driverIds: [] },
				{ vehicleId: byPlanner, personIds: [p2.id], driverIds: [] }
			];
			const ids = (
				await must(
					admin,
					`mutation($i: Int!, $p: [SplitPartInput!]!) { splitTrip(itemId: $i, parts: $p) }`,
					{ i: trip, p: parts }
				)
			).splitTrip as number[];
			const titles = async () =>
				(
					(
						await must(admin, `query($d: Int!) { items(dayId: $d) { id title time splitId } }`, {
							d: day2Split.id
						})
					).items as { id: number; title: string; time: string; splitId: number | null }[]
				).sort((a, b) => a.id - b.id);
			check(
				'Aufteilen: zwei nummerierte Teilfahrten',
				JSON.stringify((await titles()).map((i) => i.title)) ===
					'["Check-Split (1/2)","Check-Split (2/2)"]',
				await titles()
			);
			const sync = (shift: number) =>
				gql(
					admin,
					`mutation($i: Int!, $s: Int!) { syncSplit(itemId: $i, fields: ["time"], shift: $s) }`,
					{ i: ids[0], s: shift }
				);
			check(
				'Übernehmen: über Mitternacht wird abgelehnt, sonst verschoben',
				!!(await sync(60)).errors &&
					!(await sync(-30)).errors &&
					(await titles())[1].time.startsWith('23:00'),
				await titles()
			);
			const state = async (id: number) =>
				(
					await must(
						admin,
						`query($d: Int!) { items(dayId: $d) { id time delayMinutes assignments { personId } } }`,
						{ d: day2Split.id }
					)
				).items.find((i: { id: number }) => i.id === id) as {
					time: string;
					delayMinutes: number;
					assignments: { personId: number }[];
				};
			await must(admin, `mutation($i: Int!) { setShuttleDelay(itemId: $i, minutes: 10) }`, {
				i: ids[1]
			});
			await sync(-15);
			const shifted = await state(ids[1]);
			check(
				'Übernehmen: neue Uhrzeit, die Verspätung der alten ist weg',
				shifted.time.startsWith('22:45') && shifted.delayMinutes === 0,
				shifted
			);
			const endOf = async () =>
				(
					await must(admin, `query($d: Int!) { items(dayId: $d) { id time endTime } }`, {
						d: day2Split.id
					})
				).items.find((i: { id: number }) => i.id === ids[1]) as { time: string; endTime: string };
			const syncEnd = (m: number) =>
				gql(
					admin,
					`mutation($i: Int!, $m: Int!) { syncSplit(itemId: $i, fields: ["time"], shift: 0, endShift: $m) }`,
					{ i: ids[0], m }
				);
			const beforeEnd = await endOf();
			const endMoved = await syncEnd(-5);
			const afterEnd = await endOf();
			check(
				'Übernehmen: nur „Bis“ verschiebt nur „Bis“, nie vor „Von“',
				!endMoved.errors &&
					afterEnd.time === beforeEnd.time &&
					afterEnd.endTime !== beforeEnd.endTime &&
					!!(await syncEnd(-300)).errors,
				[beforeEnd, afterEnd, endMoved]
			);
			await must(admin, `mutation($i: Int!) { setShuttleDeparted(itemId: $i, departed: true) }`, {
				i: ids[1]
			});
			await sync(-15);
			check(
				'Übernehmen: Losgefahrene bleiben',
				(await state(ids[1])).time.startsWith('22:45'),
				await state(ids[1])
			);
			const { history: log } = await must(
				admin,
				`query($i: Int!) { history(kind: "item", id: $i) }`,
				{ i: ids[0] }
			);
			const oldest = log.filter((h: { canRevert: boolean }) => h.canRevert).at(-1);
			await must(admin, `mutation($h: Int!) { revertHistory(id: $h) }`, { h: oldest.id });
			const riders = (await state(ids[0])).assignments.map((a) => a.personId);
			check(
				'Zurücksetzen einer Teilfahrt: niemand sitzt in zwei Fahrzeugen',
				riders.length === 1 && riders[0] === pFill.id,
				riders
			);
			await must(admin, `mutation($i: Int!) { deleteItem(id: $i) }`, { i: ids[1] });
			const left = await titles();
			check(
				'Teilfahrt löschen: übrige ohne Nummer und nicht mehr aufgeteilt',
				left.length === 1 && left[0].title === 'Check-Split' && left[0].splitId === null,
				left
			);
			const inTrash = async (label: string) =>
				(await must(admin, `query($e: Int!) { trash(eventId: $e) }`, { e: dmun.id })).trash.find(
					(t: { label: string }) => t.label.startsWith(label)
				).id as number;
			const restore = async (label: string) =>
				must(admin, `mutation($i: Int!, $e: Int!) { restoreFromTrash(id: $i, eventId: $e) }`, {
					i: await inTrash(label),
					e: dmun.id
				});
			await restore('Check-Split');
			const again = await titles();
			check(
				'Teilfahrt wiederherstellen: beide gehören wieder zusammen',
				again.length === 2 && again[0].splitId != null && again[0].splitId === again[1].splitId,
				again
			);
			await must(admin, `mutation($i: Int!) { deleteItem(id: $i) }`, { i: ids[1] });
			// oben › Mitte › unten: Mitte löschen, oben unter unten hängen, Mitte zurückholen
			const place = async (name: string) =>
				(
					await must(
						admin,
						`mutation($e: Int!, $n: String!) { createLocation(eventId: $e, name: $n) { id } }`,
						{ e: dmun.id, n: name }
					)
				).createLocation.id as number;
			const under = (i: number, p: number) =>
				must(admin, `mutation($i: Int!, $p: Int) { setLocationParent(id: $i, parentId: $p) }`, {
					i,
					p
				});
			const top = await place('Check-Kreis oben');
			const mid = await place('Check-Kreis Mitte');
			const low = await place('Check-Kreis unten');
			await under(mid, top);
			await under(low, mid);
			await must(admin, `mutation($i: Int!) { deleteLocation(id: $i) }`, { i: mid });
			await under(top, low);
			await restore('Check-Kreis Mitte');
			const parents = new Map(
				(
					await must(admin, `query($e: Int!) { locations(eventId: $e) { id parentId } }`, {
						e: dmun.id
					})
				).locations.map((l: { id: number; parentId: number | null }) => [l.id, l.parentId])
			);
			check(
				'Ort wiederherstellen: kein Kreis',
				parents.get(mid) === top && parents.get(top) === low && parents.get(low) === null,
				[...parents]
			);
			await must(admin, `mutation($p: Int!) { deletePerson(id: $p) }`, { p: p2.id });
			// Ein offener Programmpunkt kennt die gelöschte Person noch
			check(
				'Speichern geht auch mit einer inzwischen gelöschten Person',
				!(
					await gql(
						admin,
						`mutation($i: Int!, $d: Int!, $p: [ItemPerson!]) { updateItem(id: $i, dayId: $d, title: "Check-Split", time: "12:00", people: $p) }`,
						{ i: ids[0], d: day2Split.id, p: [{ id: pFill.id }, { id: p2.id }] }
					)
				).errors
			);
		}
		check(
			'Fahrzeug löschen geht',
			!(await gql(sh, `mutation($i: Int!) { deleteVehicle(id: $i) }`, { i: bus })).errors
		);
	}

	const { createDay: day2 } = await must(
		admin,
		`mutation($e: Int!) { createDay(eventId: $e, label: "Check-Tag 2", planning: false) { id } }`,
		{ e: dmun.id }
	);
	await must(sh, `mutation($f: Int!, $t: Int!) { copyDayStarts(fromDayId: $f, toDayId: $t) }`, {
		f: day.id,
		t: day2.id
	});
	const copied = (
		await must(sh, `query($d: Int!) { dayStarts(dayId: $d) { personId locationId } }`, {
			d: day2.id
		})
	).dayStarts;
	check(
		'Startorte von Tag kopieren',
		copied.length === 1 && copied[0].locationId === locYear.id,
		copied
	);

	// ---- Shuttle-Status: Fahrer*in (Person A), Mitfahrende:r (Person C), Fremde ----
	const { createPerson: pC } = await must(
		admin,
		`mutation($e: Int!) { createPerson(eventId: $e, name: "Check Person C", email: "check.c@example.invalid") { id } }`,
		{ e: dmun.id }
	);
	const drv = await login('check.a@example.invalid');
	const pax = await login('check.c@example.invalid');
	const passengerSet = (s: typeof drv, personId: number, assigned: boolean) =>
		gql(
			s,
			`mutation($i: Int!, $p: Int!, $a: Boolean!) { setShuttlePassenger(itemId: $i, personId: $p, assigned: $a) }`,
			{ i: shuttle, p: personId, a: assigned }
		);
	const departed = (s: typeof drv, on: boolean) =>
		gql(s, `mutation($i: Int!, $d: Boolean!) { setShuttleDeparted(itemId: $i, departed: $d) }`, {
			i: shuttle,
			d: on
		});
	const arrived = (s: typeof drv, on: boolean) =>
		gql(s, `mutation($i: Int!, $a: Boolean!) { setShuttleArrived(itemId: $i, arrived: $a) }`, {
			i: shuttle,
			a: on
		});
	const lageOf = (s: typeof sh) =>
		gql(s, `query($d: Int!) { lagebild(dayId: $d, today: "2091-01-01", minutes: 600) }`, {
			d: day.id
		});
	check('Fahrer*in: Person hinzufügen geht', !(await passengerSet(drv, pC.id, true)).errors);
	{
		const added = (await lageOf(sh)).data?.lagebild?.shuttles?.find(
			(i: { id: number }) => i.id === shuttle
		);
		check(
			'Hinzugefügte Person ist als nachträglich markiert, Eingeplante nicht',
			added?.addedIds?.includes(pC.id) && !added.addedIds.includes(pDmun.id),
			added?.addedIds
		);
	}
	check(
		'Fahrer*in: Person aus fremdem Jahrgang hinzufügen wird verweigert',
		!!(await passengerSet(drv, pMunsh.id, true)).errors
	);
	check(
		'Fahrer*in: Person entfernen wird verweigert',
		!!(await passengerSet(drv, pC.id, false)).errors
	);
	const roster = (await gql(drv, `query($i: Int!) { shuttlePeople(itemId: $i) }`, { i: shuttle }))
		.data?.shuttlePeople;
	check(
		'Fahrer*in: sieht alle Namen, keine E-Mails',
		Array.isArray(roster) &&
			roster.some((p: { name: string }) => p.name === 'Check Person C') &&
			!JSON.stringify(roster).includes('@'),
		roster
	);
	const names = (s: typeof drv) =>
		gql(s, `query($i: Int!) { shuttlePeople(itemId: $i) }`, { i: shuttle });
	check(
		'Mitfahrende: Namensliste geht, Fremde nicht',
		!(await names(pax)).errors && !!(await names(nobody)).errors
	);
	const missedBy = (s: typeof drv, on: boolean) =>
		gql(
			s,
			`mutation($i: Int!, $p: Int!, $m: Boolean!) { setShuttleMissed(itemId: $i, personId: $p, missed: $m) }`,
			{ i: shuttle, p: pC.id, m: on }
		);
	check(
		'Mitfahrende: nicht mitgefahren setzen und zurücknehmen geht',
		!(await missedBy(pax, true)).errors && !(await missedBy(pax, false)).errors
	);
	check(
		'Mitfahrende: Person hinzufügen geht, entfernen nicht',
		!(await passengerSet(pax, pC.id, true)).errors &&
			!!(await passengerSet(pax, pC.id, false)).errors
	);
	check(
		'Fremde: Mitfahrende ändern wird verweigert',
		!!(await missedBy(nobody, true)).errors && !!(await passengerSet(nobody, pC.id, true)).errors
	);
	check('Fremde:r: losgefahren wird verweigert', !!(await departed(nobody, true)).errors);
	const delayed = (s: typeof drv, m: number) =>
		gql(s, `mutation($i: Int!, $m: Int!) { setShuttleDelay(itemId: $i, minutes: $m) }`, {
			i: shuttle,
			m
		});
	check(
		'Verspätung: Fremde:r verweigert, ungültig verweigert',
		!!(await delayed(nobody, 10)).errors && !!(await delayed(pax, -5)).errors
	);
	check(
		'Mitfahrende:r: Verspätung melden geht',
		!(await delayed(pax, 10)).errors &&
			(await lageOf(sh)).data?.lagebild?.shuttles?.find((i: { id: number }) => i.id === shuttle)
				?.delayMinutes === 10
	);
	check('Mitfahrende:r: losgefahren geht', !(await departed(pax, true)).errors);
	check(
		'Mitfahrende: losgefahren zurücknehmen geht, Fremde nicht',
		!!(await departed(nobody, false)).errors &&
			!(await departed(pax, false)).errors &&
			!(await departed(pax, true)).errors
	);
	check('Fremde:r: angekommen wird verweigert', !!(await arrived(nobody, true)).errors);
	const arrivedAt = async () =>
		(await lageOf(sh)).data?.lagebild?.shuttles?.find((i: { id: number }) => i.id === shuttle)
			?.arrivedAt;
	check('Mitfahrende:r: angekommen geht', !(await arrived(pax, true)).errors);
	check(
		'Mitfahrende: Ankunft zurücknehmen geht, Fremde nicht',
		!!(await arrived(nobody, false)).errors &&
			!(await arrived(pax, false)).errors &&
			!(await arrivedAt()) &&
			!(await arrived(pax, true)).errors
	);
	const firstArrival = await arrivedAt();
	check('Fahrer*in: angekommen geht', !(await arrived(drv, true)).errors);
	check(
		'Mehrfach bestätigt: die erste Ankunft zählt',
		!!firstArrival && (await arrivedAt()) === firstArrival,
		firstArrival
	);
	check(
		'Fahrer*in: nicht mitgefahren setzen geht',
		!(
			await gql(
				drv,
				`mutation($i: Int!, $p: Int!) { setShuttleMissed(itemId: $i, personId: $p, missed: true) }`,
				{ i: shuttle, p: pC.id }
			)
		).errors
	);
	const status = (await lageOf(sh)).data?.lagebild?.shuttles?.find(
		(i: { id: number }) => i.id === shuttle
	);
	check(
		'Shuttle-Rolle: sieht Status (losgefahren, angekommen, nicht mitgefahren)',
		!!status?.departedAt && !!status.arrivedAt && status.missedIds?.includes(pC.id),
		status
	);
	const countsOf = (who: typeof r) =>
		gql(who, `query($e: Int!) { assignmentCounts(eventId: $e) }`, { e: dmun.id });
	check('Einteilungen zählen: mit Leserolle', !(await countsOf(r)).errors);
	check('Einteilungen zählen: ohne Rolle verweigert', !!(await countsOf(nobody)).errors);
	const choresOf = (who: typeof r) =>
		gql(who, `query($e: Int!) { chores(eventId: $e) }`, { e: dmun.id });
	check('Aufgaben: mit Leserolle', !(await choresOf(r)).errors);
	check('Aufgaben: ohne Rolle verweigert', !!(await choresOf(nobody)).errors);
	const checksOf = (who: typeof r) =>
		gql(who, `query($d: Int!) { sendChecks(dayId: $d) }`, { d: day.id });
	check('Checkliste: ohne Rolle verweigert', !!(await checksOf(nobody)).errors);
	check('Checkliste: ohne Slack-Recht verweigert', !!(await checksOf(r)).errors);
	// Route (OSRM): nur mit schedule.read; ungültige Koordinaten gehen gar nicht erst raus.
	check(
		'Route: ohne Rolle wird verweigert',
		!!(await gql(nobody, `query { drivingRoute(fromLat: 1, fromLng: 1, toLat: 1, toLng: 1) }`))
			.errors
	);
	check(
		'Route: ungültige Koordinaten ergeben null',
		(await must(admin, `query { drivingRoute(fromLat: 91, fromLng: 0, toLat: 0, toLng: 0) }`))
			.drivingRoute === null
	);
	// Lagebild: A fährt (Start Jahrgangs-Ort), ist angekommen -> im Unterort; C hat das Shuttle verpasst
	// und keinen Startort -> bleibt am Start des Shuttles.
	const { createLocation: locElsewhere } = await must(
		admin,
		`mutation($e: Int!) { createLocation(eventId: $e, name: "Check-Ort Mensa") { id } }`,
		{ e: dmun.id }
	);
	const elsewhere = await addItem(
		day.id,
		`title: "Check-Mittag", time: "10:00", locationId: ${locElsewhere.id}`
	);
	await must(
		admin,
		`mutation($i: Int!, $p: Int!) { setAssignment(itemId: $i, personId: $p, assigned: true) }`,
		{ i: elsewhere, p: pDmun.id }
	);
	const lage = (await lageOf(sh)).data?.lagebild;
	check(
		'Lagebild: Termin woanders als die Shuttles hinbringen = Warnung',
		lage?.warnings?.some(
			(w: { kind: string; itemId: number }) => w.kind === 'plan_mismatch' && w.itemId === elsewhere
		),
		lage?.warnings
	);
	const posOf = (p: number) => lage?.positions?.find((x: { personId: number }) => x.personId === p);
	check(
		'Lagebild: Fahrer*in nach Ankunft am Ziel',
		posOf(pDmun.id)?.kind === 'at' && posOf(pDmun.id)?.locationId === locEvent.id,
		posOf(pDmun.id)
	);
	check(
		'Lagebild: verpasst = bleibt am Start',
		posOf(pC.id)?.kind === 'at' && posOf(pC.id)?.locationId === locYear.id,
		posOf(pC.id)
	);
	const startOf = lage?.starts?.find((x: { personId: number }) => x.personId === pDmun.id);
	check('Tagesverlauf: Tagesbeginn je Person', startOf?.locationId === locYear.id, lage?.starts);
	const planView = (await lageOf(r)).data?.lagebild;
	check(
		'Ablaufplan ansehen: Planungswarnungen ohne Shuttle-Berechtigung, aber nicht, wer wo ist',
		planView?.warnings?.some(
			(w: { kind: string; itemId: number }) => w.kind === 'plan_mismatch' && w.itemId === elsewhere
		) &&
			!('positions' in planView) &&
			!('slack' in planView) &&
			!!(await lageOf(nobody)).errors,
		planView
	);
	const mutable = lage?.warnings?.[0]?.key ?? 'check-key';
	const mute = (s: typeof sh, on: boolean) =>
		gql(
			s,
			`mutation($e: Int!, $k: String!, $m: Boolean!) { muteWarning(eventId: $e, key: $k, muted: $m) }`,
			{ e: dmun.id, k: mutable, m: on }
		);
	check('Leserolle ohne Shuttles: stummschalten wird verweigert', !!(await mute(r, true)).errors);
	check('Fahrer*in ohne Rolle: stummschalten wird verweigert', !!(await mute(drv, true)).errors);
	check('Shuttle-Rolle: stummschalten geht', !(await mute(sh, true)).errors);
	check(
		'Lagebild: stumme Warnung ist markiert',
		(await lageOf(sh)).data?.lagebild?.warnings?.find((w: { key: string }) => w.key === mutable)
			?.muted === true
	);
	check(
		'Shuttle-Rolle: Verspätungsschwelle ändern geht',
		!(
			await gql(sh, `mutation($e: Int!) { setShuttleLateMinutes(eventId: $e, minutes: 15) }`, {
				e: dmun.id
			})
		).errors
	);
	check(
		'Ungültige Verspätungsschwelle wird verweigert',
		!!(
			await gql(sh, `mutation($e: Int!) { setShuttleLateMinutes(eventId: $e, minutes: 999) }`, {
				e: dmun.id
			})
		).errors
	);
	// Automatische Slack-Nachrichten: einschalten braucht zusätzlich slack.send_live. Hier wird nie eingeschaltet.
	const slackMode = (s: typeof sh, mode: string, lead = 10) =>
		gql(
			s,
			`mutation($e: Int!, $m: String!, $l: Int!) { setShuttleSlack(eventId: $e, mode: $m, leadMinutes: $l) }`,
			{ e: dmun.id, m: mode, l: lead }
		);
	check(
		'Shuttle-Rolle ohne Slack-Recht: einschalten wird verweigert',
		!!(await slackMode(sh, 'test')).errors && !!(await slackMode(sh, 'live')).errors
	);
	check('Shuttle-Rolle: ausschalten geht', !(await slackMode(sh, 'off')).errors);
	check(
		'Fahrer*in ohne Rolle: Slack-Einstellung wird verweigert',
		!!(await slackMode(drv, 'off')).errors
	);
	check(
		'Slack-Einstellung: ungültige Werte werden verweigert',
		!!(await slackMode(admin, 'x')).errors && !!(await slackMode(admin, 'off', 999)).errors
	);
	const sendTest = (s: typeof sh) =>
		gql(s, `mutation($i: Int!) { sendShuttleTest(itemId: $i, kind: "trip") }`, { i: shuttle });
	check(
		'Testnachricht: ohne Slack-Recht verweigert',
		!!(await sendTest(sh)).errors && !!(await sendTest(drv)).errors
	);
	check(
		'Testnachricht: nur im Testmodus',
		!!(await sendTest(admin)).errors?.[0].message.includes('Nur an den Test-Channel')
	);
	check(
		'Orga-Channel: ohne Slack-Recht verweigert',
		!!(
			await gql(sh, `mutation($e: Int!) { setShuttleAlertChannel(eventId: $e, channel: "") }`, {
				e: dmun.id
			})
		).errors
	);
	check(
		'Orga-Channel: Name statt ID wird verweigert',
		!!(
			await gql(
				admin,
				`mutation($e: Int!) { setShuttleAlertChannel(eventId: $e, channel: "#orga") }`,
				{ e: dmun.id }
			)
		).errors
	);
	check(
		'Test-Meldungen: ohne Slack-Recht verweigert',
		!!(await gql(sh, `mutation($d: Int!) { sendShuttleAlertTest(dayId: $d) }`, { d: day.id }))
			.errors
	);
	const form = (path: string) =>
		request(admin, `${BASE}${path}`, {
			method: 'POST',
			headers: {
				'content-type': 'application/x-www-form-urlencoded',
				origin: 'https://evil.example'
			},
			body: 'payload={}'
		});
	check('Slack-Adresse ohne gültige Signatur: 401', (await form('/api/slack/dmun')).status === 401);
	check('Fremdes Formular an die übrige App: 403', (await form('/api/graphql')).status === 403);
	// Was die Nachricht nennt, steht am Shuttle.
	const body = async (detail: string) => {
		await must(
			admin,
			`mutation($i: Int!, $d: Int!, $f: Int!, $l: Int!, $s: String) { updateItem(id: $i, dayId: $d, title: "Check-Shuttle", time: "08:00", fromLocationId: $f, locationId: $l, shuttleDetail: $s) }`,
			{
				i: shuttle,
				d: day.id,
				f: locYear.id,
				l: locEvent.id,
				s: detail
			}
		);
		return (
			await must(admin, `query($d: Int!) { buildMessages(dayId: $d) { personName messageBody } }`, {
				d: day.id
			})
		).buildMessages.find((m: { personName: string }) => m.personName === 'Check Person A')
			?.messageBody as string;
	};
	// Später angelegt, aber früher am Tag: steht trotzdem zuerst
	const early = await addItem(day.id, 'title: "Check-Früh", time: "00:10"', [pDmun.id]);
	const ordered = (await body('all')) ?? '';
	check(
		'Slack: Plan nach Uhrzeit, auch bei später angelegten Punkten',
		ordered.startsWith('Erster Programmpunkt 00:10') &&
			ordered.indexOf('Check-Früh') < ordered.indexOf('Check-Shuttle'),
		ordered
	);
	await must(admin, `mutation($i: Int!) { deleteItem(id: $i) }`, { i: early });
	check(
		'Slack: Fahrer*in sieht Mitfahrende (Auswahl „roles“)',
		(await body('roles'))?.includes('Mitfahrende: Check Person C'),
		await body('roles')
	);
	check(
		'Slack: Standard zeigt Fahrer*innen und Mitfahrende',
		(await body('all'))?.includes('Fahrer*in: Check Person A; Mitfahrende: Check Person C'),
		await body('all')
	);
	check(
		'Slack: „Keine Namen“ nennt niemanden',
		!(await body('line'))?.includes('Fahrer*'),
		await body('line')
	);
	check(
		'Slack: unbekannte Auswahl der Namen wird verweigert',
		!!(
			await gql(
				admin,
				`mutation($i: Int!, $d: Int!, $f: Int!, $l: Int!) { updateItem(id: $i, dayId: $d, title: "x", fromLocationId: $f, locationId: $l, shuttleDetail: "x") }`,
				{ i: shuttle, d: day.id, f: locYear.id, l: locEvent.id }
			)
		).errors
	);
	// ---- Überschreibschutz: gespeichert wird nur auf dem Stand, den man vor sich hatte ----
	const shared = await addItem(day.id, 'title: "Check-Konflikt"', [pDmun.id]);
	const opened = {
		dayId: day.id,
		time: null,
		endTime: null,
		timeNote: null,
		title: 'Check-Konflikt',
		locationId: null,
		fromLocationId: null,
		shuttleDetail: 'all',
		teamInfo: false,
		info: false,
		chore: false,
		people: [{ id: pDmun.id, driver: false }]
	};
	const save = (title: string, base: unknown, p = pDmun.id) =>
		gql(
			admin,
			`mutation($i: Int!, $d: Int!, $t: String!, $b: JSON, $p: Int!) { updateItem(id: $i, dayId: $d, title: $t, base: $b, people: [{ id: $p }]) }`,
			{ i: shared, d: day.id, t: title, b: base, p }
		);
	const first = await save('Check-Erste', opened);
	check(
		'Überschreibschutz: passender Stand wird gespeichert',
		!first.errors && first.data.updateItem === null,
		first
	);
	const second = (await save('Check-Zweite', opened)).data?.updateItem;
	check(
		'Überschreibschutz: veralteter Stand wird gemeldet, nicht gespeichert',
		second?.current?.title === 'Check-Erste' && !!second.by && !!second.at,
		second
	);
	check(
		'Überschreibschutz: auf dem gemeldeten Stand geht es',
		(await save('Check-Zweite', second?.current)).data?.updateItem === null
	);
	check(
		'Punkt mit fremder Person speichern wird verweigert',
		!!(await save('x', null, pMunsh.id)).errors
	);

	// ---- Planungsmodus: Tag fehlt in „Mein Plan“, Fahrten sind für Beteiligte gesperrt ----
	const planning = (s: typeof sh, on: boolean) =>
		gql(s, `mutation($d: Int!, $p: Boolean!) { setDayPlanning(id: $d, planning: $p) }`, {
			d: day.id,
			p: on
		});
	const myDay = async () =>
		(
			await must(drv, `query($e: Int) { mySchedule(eventId: $e) }`, { e: dmun.id })
		).mySchedule.days.some((x: { day: { id: number } }) => x.day.id === day.id);
	check(
		'Planungsmodus: ohne schedule.edit verweigert',
		!!(await planning(drv, true)).errors && !!(await planning(sh, true)).errors
	);
	check('Mein Plan: Tag ist sichtbar', await myDay());
	check('Planungsmodus: einschalten geht', !(await planning(admin, true)).errors);
	check('Planungsmodus: Tag fehlt in „Mein Plan“', !(await myDay()));
	check(
		'Planungsmodus: Fahrer*in kann die Fahrt nicht sehen oder abhaken',
		!!(await arrived(drv, true)).errors &&
			!!(await gql(drv, `query($i: Int!) { shuttlePeople(itemId: $i) }`, { i: shuttle })).errors
	);
	check('Planungsmodus: Shuttle-Rolle sieht das Lagebild weiter', !(await lageOf(sh)).errors);
	check(
		'Planungsmodus: echter Versand wird verweigert',
		!!(
			await gql(
				admin,
				`mutation($e: Int!, $d: Int!) { sendMessages(eventId: $e, dayId: $d, test: false, entries: [{ recipient: "gibt es nicht", text: "x" }]) }`,
				{ e: dmun.id, d: day.id }
			)
		).errors?.[0].message.includes('Planungsmodus')
	);
	await planning(admin, false);
	check('Planungsmodus aus: Tag wieder in „Mein Plan“', await myDay());
	check('Shuttle-Rolle: Person entfernen geht', !(await passengerSet(sh, pC.id, false)).errors);
	check('Fahrer*in: Ankunft zurücknehmen geht', !(await arrived(drv, false)).errors);

	// ---- Querverweise: Person aus einer anderen Veranstaltung ----
	check(
		'fremde Person lässt sich keinem Programmpunkt zuordnen',
		!!(
			await gql(
				admin,
				`mutation($i: Int!, $p: Int!) { setAssignment(itemId: $i, personId: $p, assigned: true) }`,
				{ i: itemId, p: pMunsh.id }
			)
		).errors
	);
	{
		await must(
			admin,
			`mutation($i: Int!, $p: Int!) { setAssignment(itemId: $i, personId: $p, assigned: false) }`,
			{ i: itemId, p: pDmun.id }
		);
		await must(
			admin,
			`mutation($i: Int!, $p: Int!) { setAssignment(itemId: $i, personId: $p, assigned: true) }`,
			{ i: itemId, p: pDmun.id }
		);
		const { history } = await must(admin, `query($i: Int!) { history(kind: "item", id: $i) }`, {
			i: itemId
		});
		check('Einteilen steht im Verlauf', history[0].text.startsWith('Personen'), history[0]);
	}
	const { createDay: vbtDay } = await must(
		admin,
		`mutation($e: Int!) { createDay(eventId: $e, label: "Check-VBT-Tag", planning: false) { id } }`,
		{ e: dmunVbt.id }
	);
	const vbtItem = await addItem(vbtDay.id, 'title: "Check-VBT-Punkt"');
	await must(
		admin,
		`mutation($e: Int!) { a: createDay(eventId: $e, label: "History", planning: false) { id } b: createDay(eventId: $e, label: "'Aufbau'", planning: false) { id } }`,
		{ e: dmunVbt.id }
	);
	check(
		'Export: auch mit Tagen, deren Namen Excel nicht mag',
		(await request(admin, `${BASE}/api/export?eventId=${dmunVbt.id}`)).status === 200
	);
	check(
		'Person aus demselben Jahrgang lässt sich in der VBT zuordnen',
		!(
			await gql(
				admin,
				`mutation($i: Int!, $p: Int!) { setAssignment(itemId: $i, personId: $p, assigned: true) }`,
				{ i: vbtItem, p: pDmun.id }
			)
		).errors
	);
	check(
		'Tag einer anderen Veranstaltung lässt sich nicht als Ziel wählen',
		!!(
			await gql(
				admin,
				`mutation($i: Int!, $d: Int!) { updateItem(id: $i, dayId: $d, title: "x") }`,
				{ i: itemId, d: vbtDay.id }
			)
		).errors
	);
} finally {
	// Veranstaltungen löschen nimmt Tage, Orte, Personen, Jahrgänge und deren Zuweisungen mit.
	for (const id of created.events)
		await gql(admin, `mutation($id: Int!) { deleteEvent(id: $id) }`, { id });
	for (const id of created.roles)
		await gql(admin, `mutation($id: Int!) { deleteRole(id: $id) }`, { id });
}

console.log(failed() ? `\n${failed()} Prüfung(en) fehlgeschlagen` : '\nalle Prüfungen ok');
process.exit(failed() ? 1 : 0);
