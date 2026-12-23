// Slack-Nachrichten zu Shuttles: was ist wann fällig, und wie sieht die Nachricht aus? Reine
// Funktionen - gesendet wird in src/api/services/shuttleBot.ts, scripts/check-shuttle-slack.ts prüft sie.
import { routeUrls } from './locations';
import { plannedEnd, type Warning } from './positions';
import { DELAYS, delayText, isShuttle, shuttleDetailText } from './shuttles';
import { timeLabel, vehicleEmoji, vehicleLabel, type ScheduleItem } from './types';
import { parseMinutes } from './utils/dates';

export type ShuttleSlackMode = 'off' | 'test' | 'live';
export type MessageKind = 'trip' | 'late_departure' | 'late_arrival';

export const ACTIONS = {
	departed: 'shuttle_departed',
	arrived: 'shuttle_arrived',
	undoDeparted: 'shuttle_undo_departed',
	undoArrived: 'shuttle_undo_arrived',
	people: 'shuttle_people',
	delay: 'shuttle_delay'
} as const;

type Trip = Pick<
	ScheduleItem,
	| 'id'
	| 'time'
	| 'endTime'
	| 'timeNote'
	| 'title'
	| 'locationLabel'
	| 'location'
	| 'shuttleDetail'
	| 'vehicle'
	| 'personIds'
	| 'driverIds'
	| 'missedIds'
	| 'addedIds'
	| 'departedAt'
	| 'arrivedAt'
	| 'delayMinutes'
>;

// Danach wird nicht mehr erinnert: sonst löste das Einschalten alte Fahrten des Tages aus.
const REMIND_FOR = 60;

// Minuten seit 1970 in Ortszeit, damit Fahrten über Mitternacht normal vergleichbar sind.
export const absoluteMinutes = (date: string, minutes: number) =>
	Date.parse(`${date}T00:00:00Z`) / 60_000 + minutes;

// `now` wie absoluteMinutes. Die Fahrt-Nachricht kommt ab `lead` Minuten vorher, die Erinnerungen
// ab `late` Minuten nach der geplanten Abfahrt bzw. Ankunft - beides um die gemeldete Verspätung später.
export function dueKinds(
	trip: Trip,
	date: string,
	now: number,
	lead: number,
	late: number
): MessageKind[] {
	const start = parseMinutes(trip.time);
	if (start == null) return [];
	const from = absoluteMinutes(date, start) + trip.delayMinutes;
	const end = plannedEnd(trip);
	const out: MessageKind[] = [];
	const overdue = from + Math.max(late, 1);
	if (!trip.departedAt && now >= from - lead && now < overdue) out.push('trip');
	if (!trip.departedAt && now >= overdue && now < overdue + REMIND_FOR) out.push('late_departure');
	if (end != null && trip.departedAt && !trip.arrivedAt) {
		const to = absoluteMinutes(date, end) + trip.delayMinutes;
		if (now >= to + late && now < to + late + REMIND_FOR) out.push('late_arrival');
	}
	return out;
}

// Von Hand im Testmodus: Erinnerungen ergeben nur vor der Abfahrt bzw. während der Fahrt Sinn.
export const canTest = (trip: Pick<Trip, 'departedAt' | 'arrivedAt'>, kind: MessageKind) =>
	kind === 'trip' ||
	(kind === 'late_departure' ? !trip.departedAt : !!trip.departedAt && !trip.arrivedAt);

// Slack deutet &, < und > als Steuerzeichen (<!channel>, <@U…>, Links).
export const esc = (s: string) =>
	s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
const cut = (s: string, max: number) => (s.length > max ? `${s.slice(0, max - 1)}…` : s);

export interface Rendered {
	text: string;
	blocks: Record<string, unknown>[];
}

// Gelöscht oder keine Fahrt mehr: ohne Buttons, die ins Leere gingen.
export function renderCancelled(
	trip: Pick<Trip, 'time' | 'endTime' | 'timeNote' | 'title' | 'locationLabel'>
): Rendered {
	const text = `${timeLabel(trip)} ${trip.locationLabel ?? trip.title}`.trim();
	const full = `:no_entry_sign: ${esc(text)}: *Diese Fahrt entfällt.* Was jetzt gilt, steht in TMK-Bot unter „Mein Plan“.`;
	return {
		text: `${esc(text)}: Diese Fahrt entfällt.`,
		blocks: [{ type: 'section', text: { type: 'mrkdwn', text: cut(full, 2900) } }]
	};
}

export function renderTrip(
	trip: Trip,
	opts: {
		// null = Test-Channel: eine Nachricht für alle
		personId: number | null;
		kind: MessageKind;
		nameOf: (id: number) => string | undefined;
		clock: (d: Date) => string;
		departedBy?: string | null;
		arrivedBy?: string | null;
		// Nur Test-Channel: was im echten Betrieb passieren würde
		note?: string;
	}
): Rendered {
	const { personId, kind, nameOf, clock } = opts;
	const names = (ids: number[]) => ids.map(nameOf).filter(Boolean).join(', ');
	const route = `${timeLabel(trip)} ${trip.locationLabel ?? trip.title}`.trim();
	const section = (text: string) => ({
		type: 'section',
		text: { type: 'mrkdwn', text: cut(text, 2900) }
	});
	const by = (name?: string | null) => (name ? `, bestätigt von ${esc(name)}` : '');

	if (personId != null && !trip.personIds.includes(personId)) {
		const text = `${route}: Du bist für diese Fahrt nicht mehr eingeteilt.`;
		return { text, blocks: [section(esc(text))] };
	}

	const status = trip.arrivedAt
		? `:white_check_mark: Angekommen um ${clock(trip.arrivedAt)}${by(opts.arrivedBy)}`
		: trip.departedAt
			? `${vehicleEmoji(trip.vehicle)} Unterwegs seit ${clock(trip.departedAt)}${by(opts.departedBy)}`
			: 'Bitte bestätigt hier, sobald ihr losgefahren seid.';
	const reminder =
		kind === 'late_departure' && !trip.departedAt
			? ':alarm_clock: *Seid ihr schon losgefahren?* Die Abfahrt ist noch nicht bestätigt.'
			: kind === 'late_arrival' && trip.departedAt && !trip.arrivedAt
				? ':alarm_clock: *Seid ihr schon angekommen?* Die Ankunft ist noch nicht bestätigt.'
				: null;

	// Wer fehlt, steht nur unter „fehlt“.
	const present = (ids: number[]) => ids.filter((id) => !trip.missedIds.includes(id));
	const detail = shuttleDetailText(
		{ personIds: present(trip.personIds), driverIds: present(trip.driverIds) },
		personId ?? -1,
		personId == null ? 'all' : trip.shuttleDetail,
		nameOf
	);
	const changes = [
		trip.missedIds.length ? `fehlt: ${names(trip.missedIds)}` : '',
		trip.addedIds.length ? `zusätzlich: ${names(trip.addedIds)}` : ''
	].filter(Boolean);

	const blocks: Record<string, unknown>[] = [];
	if (opts.note)
		blocks.push({
			type: 'context',
			elements: [{ type: 'mrkdwn', text: cut(`:test_tube: ${esc(opts.note)}`, 2900) }]
		});
	if (reminder) blocks.push(section(reminder));
	const vehicle = trip.vehicle ? `Fahrzeug: ${vehicleLabel(trip.vehicle)}` : '';
	blocks.push(
		section(
			[
				`${vehicleEmoji(trip.vehicle)} *${esc(route)}*`,
				esc(trip.title),
				vehicle && esc(vehicle),
				personId != null && present(trip.driverIds).includes(personId) ? ':key: Du fährst' : '',
				detail ? esc(detail) : ''
			]
				.filter(Boolean)
				.join('\n')
		)
	);
	const links = trip.arrivedAt ? null : routeUrls(trip.location);
	if (links)
		blocks.push(
			section(
				`:round_pushpin: Ziel: ${esc(trip.location!.address ?? trip.location!.name)}\nRoute starten: <${esc(links.google)}|Google Maps> · <${esc(links.apple)}|Apple Karten>`
			)
		);
	if (changes.length)
		blocks.push(
			section(
				`${trip.personIds.length - trip.missedIds.length} von ${trip.personIds.length} dabei · ${esc(changes.join(' · '))}`
			)
		);
	const delay = delayText(trip);
	blocks.push(
		section(delay ? `:hourglass_flowing_sand: *Verspätung ${delay}*\n${status}` : status)
	);

	const button = (text: string, action_id: string, primary = false) => ({
		type: 'button',
		text: { type: 'plain_text', text },
		action_id,
		value: String(trip.id),
		...(primary ? { style: 'primary' } : {})
	});
	if (trip.arrivedAt)
		blocks.push({
			type: 'actions',
			elements: [button('Ankunft zurücknehmen', ACTIONS.undoArrived)]
		});
	else {
		const elements = [
			trip.departedAt
				? button('Angekommen', ACTIONS.arrived, true)
				: button('Losgefahren', ACTIONS.departed, true),
			button('Mitfahrende ändern', ACTIONS.people),
			...(trip.departedAt ? [button('Losgefahren zurücknehmen', ACTIONS.undoDeparted)] : [])
		];
		const option = (minutes: number) => ({
			text: { type: 'plain_text', text: minutes ? `${minutes} Min. später` : 'Pünktlich' },
			value: `${trip.id}:${minutes}`
		});
		const select = {
			type: 'static_select',
			action_id: ACTIONS.delay,
			placeholder: { type: 'plain_text', text: 'Verspätung melden' },
			options: [...DELAYS, 0].map(option),
			...(DELAYS.includes(trip.delayMinutes) ? { initial_option: option(trip.delayMinutes) } : {})
		};
		// Neue block_id, sonst behält Slack die alte Auswahl in der Anzeige.
		blocks.push({
			type: 'actions',
			block_id: `trip-${trip.delayMinutes}`,
			elements: [...elements, select]
		});
	}
	// text = Vorschau in der Benachrichtigung
	return { text: `${reminder ? 'Erinnerung: ' : ''}${esc(route)}`, blocks };
}

// Fenster „Mitfahrende ändern“. private_metadata merkt sich den Stand beim Öffnen, damit beim
// Speichern nur die eigenen Änderungen gelten und nicht die von anderen überschrieben werden.
export interface PeopleState {
	item: number;
	missed: number[];
	added: number[];
}

export function peopleModal(
	trip: Trip,
	roster: {
		id: number;
		name: string;
		busy: string | null;
		place: 'here' | 'away' | 'unknown';
		absent: boolean;
	}[]
): Record<string, unknown> {
	const option = (id: number, label: string) => ({
		text: { type: 'plain_text', text: cut(label, 75) },
		value: String(id)
	});
	const names = new Map(roster.map((p) => [p.id, p.name]));
	const planned = trip.personIds.map((id) => option(id, names.get(id) ?? `#${id}`));
	// Schon Hinzugefügte bleiben wählbar, damit man sie wieder abwählen kann.
	const others = roster.filter(
		(p) => !trip.personIds.includes(p.id) || trip.addedIds.includes(p.id)
	);
	const groups: { label: object; options: ReturnType<typeof option>[] }[] = [];
	for (const [title, list] of [
		['An deinem Ort', others.filter((p) => !p.absent && !p.busy && p.place === 'here')],
		['An einem anderen Ort', others.filter((p) => !p.absent && !p.busy && p.place !== 'here')],
		['Zur gleichen Zeit schon in einem anderen Shuttle', others.filter((p) => !p.absent && p.busy)],
		['Abwesend', others.filter((p) => p.absent)]
	] as const)
		for (let i = 0; i < list.length; i += 100)
			groups.push({
				label: { type: 'plain_text', text: title },
				options: list
					.slice(i, i + 100)
					.map((p) =>
						option(
							p.id,
							p.busy
								? `${p.name} (${p.busy})`
								: p.place === 'unknown' && !p.absent
									? `${p.name} (Ort unbekannt)`
									: p.name
						)
					)
			});

	const pick = (
		block_id: string,
		text: string,
		placeholder: string,
		source: object,
		initial: object[]
	) => ({
		type: 'input',
		block_id,
		optional: true,
		label: { type: 'plain_text', text },
		element: {
			type: 'multi_static_select',
			action_id: 'people',
			placeholder: { type: 'plain_text', text: placeholder },
			...source,
			...(initial.length ? { initial_options: initial } : {})
		}
	});
	const state: PeopleState = { item: trip.id, missed: trip.missedIds, added: trip.addedIds };
	const chosen = (ids: number[], all: ReturnType<typeof option>[]) =>
		all.filter((o) => ids.includes(Number(o.value)));
	const blocks: object[] = [
		{
			type: 'section',
			text: {
				type: 'mrkdwn',
				text: `*${esc(cut(`${timeLabel(trip)} ${trip.locationLabel ?? trip.title}`.trim(), 2000))}*`
			}
		}
	];
	if (planned.length)
		blocks.push(
			pick(
				'missed',
				'Wer fehlt?',
				'Niemand',
				{ options: planned.slice(0, 100) },
				chosen(trip.missedIds, planned.slice(0, 100))
			)
		);
	if (groups.length)
		blocks.push(
			pick(
				'added',
				'Wer ist zusätzlich dabei?',
				'Niemand',
				{ option_groups: groups },
				chosen(
					trip.addedIds,
					groups.flatMap((g) => g.options)
				)
			)
		);
	return {
		type: 'modal',
		callback_id: ACTIONS.people,
		private_metadata: JSON.stringify(state),
		title: { type: 'plain_text', text: 'Mitfahrende ändern' },
		submit: { type: 'plain_text', text: 'Speichern' },
		close: { type: 'plain_text', text: 'Abbrechen' },
		blocks
	};
}

// Was hat sich gegenüber dem Stand beim Öffnen geändert?
export function peopleChanges(before: PeopleState, after: { missed: number[]; added: number[] }) {
	const diff = (a: number[], b: number[]) => a.filter((id) => !b.includes(id));
	return {
		missed: diff(after.missed, before.missed),
		present: diff(before.missed, after.missed),
		added: diff(after.added, before.added),
		removed: diff(before.added, after.added)
	};
}

// ---- Meldungen ans Orga-Team ----

export interface Alert {
	key: string;
	text: string;
}

// Was das Orga-Team jetzt wissen muss. Nur Aktuelles, damit beim Einschalten nicht der ganze Tag
// gemeldet wird; `all` (Test von Hand) lässt die Zeitfenster weg.
export function dueAlerts(
	warnings: (Warning & { muted: boolean })[],
	items: Pick<
		ScheduleItem,
		| 'id'
		| 'time'
		| 'endTime'
		| 'title'
		| 'timeNote'
		| 'locationLabel'
		| 'fromLocationId'
		| 'missedIds'
		| 'delayMinutes'
		| 'departedAt'
		| 'arrivedAt'
	>[],
	nameOf: (id: number) => string | undefined,
	now: number,
	all = false
): Alert[] {
	const byId = new Map(items.map((i) => [i.id, i]));
	const near = (minutes: number | null, before: number, after: number) =>
		all || (minutes != null && now >= minutes - before && now <= minutes + after);
	const out = new Map<string, Alert>();
	const add = (key: string, text: string) => void (out.has(key) || out.set(key, { key, text }));

	for (const i of items.filter(isShuttle)) {
		const name = `${timeLabel(i)} ${i.locationLabel ?? i.title}`.trim();
		const end = plannedEnd(i) ?? parseMinutes(i.time);
		if (!near(end, 24 * 60, 120)) continue;
		const delay = delayText(i);
		if (delay)
			add(
				`delay:${i.id}:${i.delayMinutes}`,
				`:hourglass_flowing_sand: ${esc(name)}: Verspätung ${delay}`
			);
		for (const p of i.missedIds)
			add(
				`missed:${i.id}:${p}`,
				`:bust_in_silhouette: ${esc(nameOf(p) ?? '?')} fehlt bei ${esc(name)}`
			);
	}
	for (const w of warnings) {
		const item = byId.get(w.itemId);
		if (w.muted || !item) continue;
		const planned = w.kind === 'late_arrival' ? plannedEnd(item) : parseMinutes(item.time);
		if (w.kind === 'late_departure' || w.kind === 'late_arrival') {
			if (near(planned == null ? null : planned + item.delayMinutes, 0, 120))
				add(w.key, `:alarm_clock: ${esc(w.text)}`);
		} else if (
			(w.kind === 'plan_mismatch' || w.kind === 'live_mismatch' || w.kind === 'chain') &&
			near(planned, 30, 30)
		) {
			// Plan- und Live-Warnung zur selben Person und zum selben Punkt sind dieselbe Meldung.
			add(`place:${w.personId}:${w.itemId}`, `:round_pushpin: ${esc(w.text)}`);
		}
	}
	return [...out.values()];
}

export function renderAlerts(alerts: Alert[], title: string, url: string | null): Rendered {
	const MAX = 30;
	const lines = alerts.slice(0, MAX).map((a) => a.text);
	if (alerts.length > MAX) lines.push(`… und ${alerts.length - MAX} weitere im Lagebild`);
	const blocks: Record<string, unknown>[] = [
		{
			type: 'section',
			text: {
				type: 'mrkdwn',
				text: `*${esc(title)}*${url ? ` · <${esc(url)}|Lagebild öffnen>` : ''}`
			}
		}
	];
	// Ein Abschnitt darf höchstens 3000 Zeichen haben.
	for (let i = 0; i < lines.length; i += 10)
		blocks.push({
			type: 'section',
			text: { type: 'mrkdwn', text: cut(lines.slice(i, i + 10).join('\n'), 2900) }
		});
	return {
		text: `${esc(title)}: ${alerts.length} ${alerts.length === 1 ? 'Meldung' : 'Meldungen'}`,
		blocks
	};
}
