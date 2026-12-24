// Meldungen ans Orga-Team in einen Slack-Channel: Fahrt überfällig oder verspätet, Person fehlt,
// Person zum nächsten Termin am falschen Ort. Jede Meldung kommt einmal, Stummgeschaltetes nie.
import { error } from '@sveltejs/kit';
import { and, eq, inArray, ne } from 'drizzle-orm';
import * as env from '$app/env/private';
import { dueAlerts, renderAlerts, type Alert } from '#lib/shuttleSlack.ts';
import { eventLabel } from '#lib/types.ts';
import { db, schema } from '#api/db/db.ts';
import { getEvent } from './events';
import { getDay } from './schedule';
import { berlinNow, settingsOf, type Settings } from './shuttleBot';
import { loadSituation } from './shuttles';
import { isRejected, postAs, slackClient, testChannelOf } from './slack';

const { events, scheduleDays, shuttleAlerts } = schema;

const channelOf = (s: Settings) =>
	s.mode === 'test' ? testChannelOf(s.ws) : s.mode === 'live' ? s.alertChannel : null;

async function openAlerts(dayId: number, all: boolean): Promise<Alert[]> {
	const now = berlinNow();
	const { warnings, dayItems, persons } = await loadSituation(dayId, now);
	const names = new Map(persons.map((p) => [p.id, p.name]));
	return dueAlerts(warnings, dayItems, (id) => names.get(id), now.minutes, all);
}

async function post(s: Settings, channel: string, alerts: Alert[], test: boolean): Promise<void> {
	const title = `${test ? 'Test: ' : ''}${eventLabel(await getEvent(s.eventId))}`;
	const url = env.ORIGIN ? `${env.ORIGIN}/lage?event=${s.eventId}` : null;
	await postAs(s.ws, 'ping', {
		channel,
		...renderAlerts(alerts, title, url),
		unfurl_links: false,
		unfurl_media: false
	});
}

// Läuft im Takt des Shuttle-Bots. ponytail: nur der heutige Tag; eine Fahrt über Mitternacht wird
// danach nicht mehr gemeldet (die Erinnerung an die Mitfahrenden kommt trotzdem).
export async function alertTick(): Promise<void> {
	const days = await db
		.select({ id: scheduleDays.id, eventId: scheduleDays.eventId })
		.from(scheduleDays)
		.innerJoin(events, eq(events.id, scheduleDays.eventId))
		.where(
			and(
				ne(events.shuttleSlack, 'off'),
				eq(scheduleDays.planning, false),
				eq(scheduleDays.date, berlinNow().date)
			)
		);
	for (const day of days) {
		const settings = await settingsOf(day.eventId);
		const channel = channelOf(settings);
		if (!channel) continue;
		const open = await openAlerts(day.id, false);
		if (open.length === 0) continue;
		// Im Test Gezeigtes meldet „live“ noch einmal
		const keyOf = (a: Alert) => (settings.mode === 'test' ? `test:${a.key}` : a.key);
		// Erst eintragen, dann senden (wie bei den Nachrichten zu Fahrten).
		const rows = await db
			.insert(shuttleAlerts)
			.values(open.map((a) => ({ eventId: day.eventId, key: keyOf(a) })))
			.onConflictDoNothing()
			.returning({ id: shuttleAlerts.id, key: shuttleAlerts.key });
		if (rows.length === 0) continue;
		const fresh = new Set(rows.map((r) => r.key));
		try {
			await post(
				settings,
				channel,
				open.filter((a) => fresh.has(keyOf(a))),
				settings.mode === 'test'
			);
		} catch (e) {
			console.error(
				'[shuttle-slack] Meldung ans Orga-Team nicht gesendet:',
				e instanceof Error ? e.message : e
			);
			if (isRejected(e))
				await db.delete(shuttleAlerts).where(
					inArray(
						shuttleAlerts.id,
						rows.map((r) => r.id)
					)
				);
		}
	}
}

export async function sendAlertTest(dayId: number): Promise<number> {
	const settings = await settingsOf((await getDay(dayId)).eventId);
	if (settings.mode !== 'test')
		error(
			400,
			'Testnachrichten gehen nur, wenn „Nachrichten zu Fahrten“ auf „Nur an den Test-Channel“ steht.'
		);
	const open = await openAlerts(dayId, true);
	if (open.length)
		await post(settings, testChannelOf(settings.ws), open, true).catch((e) =>
			error(502, `Slack hat die Nachricht nicht angenommen: ${e instanceof Error ? e.message : e}`)
		);
	return open.length;
}

export async function setAlertChannel(eventId: number, value: string): Promise<void> {
	const channel = value.trim() || null;
	if (channel) {
		if (!/^[CG][A-Z0-9]{6,}$/.test(channel))
			error(400, 'Bitte die Channel-ID eintragen (beginnt mit C), nicht den Namen.');
		const { ws } = await settingsOf(eventId);
		const info = await slackClient(ws)
			.conversations.info({ channel })
			.catch(() => null);
		if (!info?.channel?.is_member)
			error(400, 'Der Bot ist nicht in diesem Channel. Bitte dort mit /invite hinzufügen.');
	}
	await db.update(events).set({ shuttleAlertChannel: channel }).where(eq(events.id, eventId));
}
