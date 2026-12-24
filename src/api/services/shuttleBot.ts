// Automatische Slack-Nachrichten zu Shuttles: kurz vor der Abfahrt eine Nachricht je Person mit
// Buttons für „losgefahren“, „angekommen“ und „Mitfahrende ändern“, dazu je eine Erinnerung, wenn
// niemand bestätigt. Verschickte Nachrichten folgen danach dem Stand in der Datenbank - egal ob der
// sich per Slack, im Lagebild oder im Ablaufplan ändert.
import { error } from '@sveltejs/kit';
import { and, eq, gte, inArray, isNull, ne, sql } from 'drizzle-orm';
import { isShuttle } from '#lib/shuttles.ts';
import {
	absoluteMinutes,
	canTest,
	dueKinds,
	renderCancelled,
	renderTrip,
	type MessageKind,
	type ShuttleSlackMode
} from '#lib/shuttleSlack.ts';
import { workspaceOf, type Person, type ScheduleItem, type Workspace } from '#lib/types.ts';
import { db, schema } from '#api/db/db.ts';
import { announceChange } from './live';
import { listPeople } from './people';
import { listItems } from './schedule';
import { isRejected, missingConfig, postAs, slackClient, slackIdsOf, testChannelOf } from './slack';

const { editions, events, scheduleDays, scheduleItems, shuttleMessages } = schema;

const TICK = 30_000;
const DAY = 24 * 60;

// Uhrzeit in Deutschland, unabhängig von der Zeitzone des Servers.
const berlin = new Intl.DateTimeFormat('sv-SE', {
	timeZone: 'Europe/Berlin',
	dateStyle: 'short',
	timeStyle: 'short'
});
export function berlinNow(at = new Date()): { date: string; minutes: number } {
	const [date, time] = berlin.format(at).split(' ');
	const [h, m] = time.split(':').map(Number);
	return { date, minutes: h * 60 + m };
}
const clock = (d: Date) => berlin.format(d).split(' ')[1];

export interface Settings {
	eventId: number;
	mode: ShuttleSlackMode;
	lead: number;
	late: number;
	ws: Workspace;
	alertChannel: string | null;
}

const settingsColumns = {
	eventId: events.id,
	mode: events.shuttleSlack,
	lead: events.shuttleSlackLead,
	late: events.shuttleLateMinutes,
	alertChannel: events.shuttleAlertChannel,
	project: editions.project
};

export async function settingsOf(eventId: number): Promise<Settings> {
	const [row] = await db
		.select(settingsColumns)
		.from(events)
		.innerJoin(editions, eq(editions.id, events.editionId))
		.where(eq(events.id, eventId));
	if (!row) error(404, 'Veranstaltung nicht gefunden.');
	return { ...row, ws: workspaceOf(row.project) };
}

export async function workspaceOfEvent(eventId: number): Promise<Workspace> {
	return (await settingsOf(eventId)).ws;
}

// ---- Senden und aktualisieren -----------------------------------------------------

// Eine Nachricht nach der anderen: Slack begrenzt die Anfragen pro Minute, und zwei gleichzeitige
// Läufe würden sich beim Aktualisieren überholen.
// ponytail: eine Schlange für alle Workspaces; je Workspace eine, falls Konferenzen parallel laufen.
let queue: Promise<unknown> = Promise.resolve();
export function enqueue(work: () => Promise<void>): Promise<void> {
	const next = queue
		.then(work)
		.catch((e) => console.error('[shuttle-slack]', e instanceof Error ? e.message : e));
	queue = next;
	return next;
}

const keyOf = (personId: number | null, kind: MessageKind) => `${personId ?? 'test'}:${kind}`;

// Bringt die Slack-Nachrichten einer Fahrt auf den Stand der Datenbank: fällige senden, verschickte
// ändern. Wer zu einer schon angekündigten Fahrt dazukommt, bekommt sie auch nach der Abfahrt noch.
// `test`: diese Nachricht unabhängig von der Uhrzeit (neu) in den Test-Channel schicken.
async function syncTrip(itemId: number, at = new Date(), test?: MessageKind): Promise<void> {
	const [row] = await db
		.select({
			dayId: scheduleItems.dayId,
			eventId: scheduleItems.eventId,
			date: scheduleDays.date,
			planning: scheduleDays.planning,
			departedBy: scheduleItems.departedBy,
			arrivedBy: scheduleItems.arrivedBy
		})
		.from(scheduleItems)
		.innerJoin(scheduleDays, eq(scheduleDays.id, scheduleItems.dayId))
		.where(eq(scheduleItems.id, itemId));
	// Planungsmodus: nichts Neues, und schon Verschicktes bleibt stehen, bis der Tag wieder sichtbar ist.
	if (!row || (row.planning && !test)) return;
	const [settings, people, items, sent] = await Promise.all([
		settingsOf(row.eventId),
		listPeople(row.eventId),
		listItems([row.dayId]),
		db.select().from(shuttleMessages).where(eq(shuttleMessages.itemId, itemId))
	]);
	const trip = items.find((i) => i.id === itemId);
	if (!trip) return;
	// Aus der Fahrt wurde ein normaler Programmpunkt: angekündigt war sie trotzdem.
	if (!isShuttle(trip)) {
		for (const m of sent) await edit(m, renderCancelled(trip));
		return;
	}

	const now = berlinNow(at);
	const due =
		row.date && settings.mode !== 'off'
			? dueKinds(
					trip,
					row.date,
					absoluteMinutes(now.date, now.minutes),
					settings.lead,
					settings.late
				)
			: [];
	const nameOf = new Map(people.map((p) => [p.id, p.name]));
	// E-Mail, oder der Name, wenn an der Person keine steht (shuttleAccess)
	const nameBy = (by: string | null) =>
		by ? (people.find((p) => p.email === by || p.name === by)?.name ?? null) : null;
	const slackIds =
		settings.mode === 'live'
			? (
					await slackIdsOf(
						settings.ws,
						people.filter((p) => trip.personIds.includes(p.id))
					)
				).ids
			: new Map<number, string>();

	const render = (personId: number | null, kind: MessageKind) =>
		renderTrip(trip, {
			personId,
			kind,
			nameOf: (id) => nameOf.get(id),
			clock,
			departedBy: nameBy(row.departedBy),
			arrivedBy: nameBy(row.arrivedBy),
			note:
				personId == null
					? `Test: Im echten Betrieb ${trip.personIds.length === 1 ? 'bekäme diese Nachricht 1 Person' : `bekämen diese Nachricht ${trip.personIds.length} Personen`}. Die Knöpfe ändern den echten Masterplan.`
					: undefined
		});

	// Schon verschickte aktualisieren - auch nach dem Ausschalten, sonst zeigten sie Falsches.
	for (const m of sent) await edit(m, render(m.personId, m.kind));

	if (test) {
		if (settings.mode !== 'test')
			error(
				400,
				'Testnachrichten gehen nur, wenn „Nachrichten zu Fahrten“ auf „Nur an den Test-Channel“ steht.'
			);
		if (!canTest(trip, test)) error(400, 'Diese Erinnerung passt nicht zum Stand der Fahrt.');
		const old = sent.find((m) => m.personId == null && m.kind === test);
		if (old) {
			// Die alte Nachricht würde nicht mehr aktualisiert, deshalb weg damit.
			if (old.ts && old.channel)
				await slackClient(old.workspace as Workspace)
					.chat.delete({ channel: old.channel, ts: old.ts })
					.catch(() => {});
			await db.delete(shuttleMessages).where(eq(shuttleMessages.id, old.id));
		}
		const failed = await send(
			itemId,
			null,
			test,
			settings.ws,
			testChannelOf(settings.ws),
			render(null, test)
		);
		if (failed) error(502, `Slack hat die Nachricht nicht angenommen: ${failed}`);
		return;
	}

	if (settings.mode === 'off') return;
	const has = new Set(sent.map((m) => keyOf(m.personId, m.kind)));
	const announced = sent.some(
		(m) => m.kind === 'trip' && (m.personId == null) === (settings.mode === 'test')
	);
	const recipients: (number | null)[] = settings.mode === 'test' ? [null] : trip.personIds;
	for (const personId of recipients) {
		const kinds = due.filter((k) => k === 'trip' || has.has(keyOf(personId, 'trip')));
		if (announced && !trip.arrivedAt && !kinds.includes('trip')) kinds.push('trip');
		for (const kind of kinds) {
			if (has.has(keyOf(personId, kind))) continue;
			// Wer fehlt, wird nicht erinnert.
			if (kind !== 'trip' && personId != null && trip.missedIds.includes(personId)) continue;
			const to = personId == null ? testChannelOf(settings.ws) : slackIds.get(personId);
			if (to) await send(itemId, personId, kind, settings.ws, to, render(personId, kind));
		}
	}
}

// Bringt eine verschickte Nachricht auf den neuen Stand, wenn er sich unterscheidet.
async function edit(
	m: typeof shuttleMessages.$inferSelect,
	message: ReturnType<typeof renderTrip>
): Promise<void> {
	if (!m.ts || !m.channel) return;
	const content = JSON.stringify(message);
	if (content === m.content) return;
	const remember = () =>
		db.update(shuttleMessages).set({ content }).where(eq(shuttleMessages.id, m.id));
	try {
		// attachments leeren: sonst behält Slack beim Bearbeiten eine alte Link-Vorschau (Google Maps).
		await slackClient(m.workspace as Workspace).chat.update({
			channel: m.channel,
			ts: m.ts,
			...message,
			attachments: []
		} as never);
		await remember();
	} catch (e) {
		console.error(
			`[shuttle-slack] Nachricht ${m.id} nicht aktualisiert:`,
			e instanceof Error ? e.message : e
		);
		// Z.B. gelöscht: nicht alle 30 Sekunden wieder versuchen.
		if (isRejected(e)) await remember();
	}
}

/**
 * Führt etwas aus, das Fahrten einer Veranstaltung löschen kann (Punkt, Tag, Import, Veranstaltung).
 * Mit der Fahrt verschwindet auch der Eintrag ihrer Nachrichten, deshalb vorher gemerkt: Danach
 * steht in den angekündigten, dass die Fahrt entfällt. Schon Angekommene und Älteres bleiben stehen.
 */
export async function cancellingTrips<T>(eventId: number, work: () => Promise<T>): Promise<T> {
	const sent = await db
		.select({ message: shuttleMessages, dayId: scheduleItems.dayId })
		.from(shuttleMessages)
		.innerJoin(scheduleItems, eq(scheduleItems.id, shuttleMessages.itemId))
		.where(
			and(
				eq(scheduleItems.eventId, eventId),
				isNull(scheduleItems.arrivedAt),
				gte(shuttleMessages.createdAt, sql`now() - interval '24 hours'`)
			)
		);
	const items = await listItems([...new Set(sent.map((s) => s.dayId))]);
	const result = await work();
	if (sent.length) {
		const left = new Set(
			(
				await db
					.select({ id: scheduleItems.id })
					.from(scheduleItems)
					.where(eq(scheduleItems.eventId, eventId))
			).map((r) => r.id)
		);
		enqueue(async () => {
			for (const { message } of sent) {
				const trip = items.find((i) => i.id === message.itemId);
				if (trip && !left.has(trip.id)) await edit(message, renderCancelled(trip));
			}
		});
	}
	return result;
}

// Ergebnis: Fehlertext oder null.
async function send(
	itemId: number,
	personId: number | null,
	kind: MessageKind,
	ws: Workspace,
	to: string,
	message: ReturnType<typeof renderTrip>
): Promise<string | null> {
	// Erst eintragen, dann senden: lieber fehlt nach einem Absturz eine Nachricht, als dass sie doppelt kommt.
	const [row] = await db
		.insert(shuttleMessages)
		.values({ itemId, personId, kind, workspace: ws })
		.onConflictDoNothing()
		.returning({ id: shuttleMessages.id });
	if (!row) return null;
	try {
		const res = await postAs(ws, 'ping', {
			channel: to,
			...message,
			unfurl_links: false,
			unfurl_media: false
		});
		await db
			.update(shuttleMessages)
			.set({ channel: res.channel, ts: res.ts, content: JSON.stringify(message) })
			.where(eq(shuttleMessages.id, row.id));
		return null;
	} catch (e) {
		console.error(
			`[shuttle-slack] Fahrt ${itemId}, Person ${personId ?? 'Test-Channel'} nicht gesendet:`,
			e instanceof Error ? e.message : e
		);
		// Sicher nicht angekommen: freigeben, damit der nächste Takt es noch einmal versucht.
		if (isRejected(e)) await db.delete(shuttleMessages).where(eq(shuttleMessages.id, row.id));
		return e instanceof Error ? e.message : String(e);
	}
}

// Nach jeder Änderung am Status oder an den Mitfahrenden; läuft im Hintergrund.
export function tripChanged(itemId: number): void {
	announceChange();
	enqueue(() => syncTrip(itemId));
}

// Von Hand ausgelöst; Fehler gehen an die auslösende Person statt nur ins Protokoll.
export function sendTest(itemId: number, kind: unknown): Promise<void> {
	if (kind !== 'trip' && kind !== 'late_departure' && kind !== 'late_arrival')
		error(400, 'Unbekannte Nachricht.');
	const result = queue.then(() => syncTrip(itemId, new Date(), kind));
	queue = result.catch(() => {});
	return result;
}

// Regelmäßig: fällige Fahrten der eingeschalteten Veranstaltungen und alle kürzlich verschickten
// (deren Punkt könnte im Ablaufplan geändert worden sein).
export async function tick(at = new Date()): Promise<void> {
	const now = berlinNow(at);
	const minutes = absoluteMinutes(now.date, now.minutes);
	const iso = (offset: number) =>
		new Date((absoluteMinutes(now.date, 0) + offset * DAY) * 60_000).toISOString().slice(0, 10);
	const ids = new Set<number>();

	const active = await db
		.select(settingsColumns)
		.from(events)
		.innerJoin(editions, eq(editions.id, events.editionId))
		.where(ne(events.shuttleSlack, 'off'));
	for (const ev of active) {
		const days = await db
			.select({ id: scheduleDays.id, date: scheduleDays.date })
			.from(scheduleDays)
			.where(
				and(
					eq(scheduleDays.eventId, ev.eventId),
					inArray(scheduleDays.date, [iso(-1), iso(0), iso(1)])
				)
			);
		for (const item of (await listItems(days.map((d) => d.id))).filter(isShuttle)) {
			const date = days.find((d) => d.id === item.dayId)!.date!;
			if (dueKinds(item, date, minutes, ev.lead, ev.late).length) ids.add(item.id);
		}
	}
	const recent = await db
		.selectDistinct({ itemId: shuttleMessages.itemId })
		.from(shuttleMessages)
		.where(gte(shuttleMessages.createdAt, sql`now() - interval '24 hours'`));
	for (const r of recent) ids.add(r.itemId);
	for (const id of ids) {
		try {
			await syncTrip(id, at);
		} catch (e) {
			console.error(`[shuttle-slack] Fahrt ${id}:`, e instanceof Error ? e.message : e);
		}
	}
}

// Auf globalThis, damit ein Neuladen im Dev-Server keinen zweiten Takt startet.
const holder = globalThis as { shuttleBot?: ReturnType<typeof setInterval> };
export function startShuttleBot(also: () => Promise<void>): void {
	clearInterval(holder.shuttleBot);
	let waiting = false;
	holder.shuttleBot = setInterval(() => {
		if (waiting) return;
		waiting = true;
		enqueue(async () => {
			await tick();
			await also();
		}).finally(() => (waiting = false));
	}, TICK);
	// Der Takt allein soll den Prozess beim Beenden nicht am Leben halten.
	holder.shuttleBot.unref();
}

// ---- Einstellungen und Anzeige im Lagebild ----------------------------------------

export async function setShuttleSlack(eventId: number, mode: unknown, lead: number): Promise<void> {
	if (mode !== 'off' && mode !== 'test' && mode !== 'live') error(400, 'Unbekannte Auswahl.');
	if (!Number.isInteger(lead) || lead < 0 || lead > 240) error(400, 'Bitte 0 bis 240 Minuten.');
	if (mode !== 'off') {
		const missing = missingConfig(await workspaceOfEvent(eventId), mode);
		if (missing.length) error(400, `Auf dem Server fehlt noch: ${missing.join(', ')}`);
	}
	await db
		.update(events)
		.set({ shuttleSlack: mode, shuttleSlackLead: lead })
		.where(eq(events.id, eventId));
}

export interface SlackReach {
	mode: ShuttleSlackMode;
	leadMinutes: number;
	alertChannel: string | null;
	// Mitfahrende des Tages, die keine Nachricht bekommen (nur bei „live“)
	unreachable: { personId: number; reason: 'no_email' | 'not_in_slack' }[];
	// Slack liefert gar keine E-Mails: Scope users:read.email fehlt oder Slack ist nicht erreichbar
	noEmails: boolean;
}

export async function slackReach(
	eventId: number,
	people: Person[],
	shuttles: ScheduleItem[]
): Promise<SlackReach> {
	const { mode, lead, ws, alertChannel } = await settingsOf(eventId);
	const out: SlackReach = {
		mode,
		leadMinutes: lead,
		alertChannel,
		unreachable: [],
		noEmails: false
	};
	if (mode !== 'live') return out;
	const travelling = new Set(shuttles.flatMap((s) => s.personIds));
	const riders = people.filter((p) => travelling.has(p.id));
	// Ein Slack-Ausfall darf das Lagebild nicht aufhalten.
	const found = await Promise.race([
		slackIdsOf(ws, riders),
		new Promise<null>((r) => setTimeout(r, 3000, null))
	]);
	if (!found) return { ...out, noEmails: true };
	const missing = riders.filter((p) => !found.ids.has(p.id));
	if (found.noEmails && missing.length) return { ...out, noEmails: true };
	for (const p of missing)
		out.unreachable.push({ personId: p.id, reason: p.email ? 'not_in_slack' : 'no_email' });
	return out;
}
