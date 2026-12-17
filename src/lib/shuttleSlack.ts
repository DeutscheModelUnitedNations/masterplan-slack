// Slack-Nachrichten zu Shuttles: was ist wann fällig, und wie sieht die Nachricht aus? Reine
// Funktionen - gesendet wird in src/api/services/shuttleBot.ts, scripts/check-shuttle-slack.ts prüft sie.
import { routeUrls } from './locations';
import { plannedEnd } from './positions';
import { shuttleDetailText } from './shuttles';
import { timeLabel, type ScheduleItem } from './types';
import { parseMinutes } from './utils/dates';

export type ShuttleSlackMode = 'off' | 'test' | 'live';
export type MessageKind = 'trip' | 'late_departure' | 'late_arrival';

export const ACTIONS = { departed: 'shuttle_departed', arrived: 'shuttle_arrived', people: 'shuttle_people' } as const;
// Reiner Link; Slack meldet den Klick trotzdem, der Server ignoriert ihn.
const ROUTE = 'shuttle_route';

type Trip = Pick<
	ScheduleItem,
	'id' | 'time' | 'endTime' | 'timeNote' | 'title' | 'locationLabel' | 'location' | 'shuttleDetail' | 'personIds' | 'driverIds' | 'missedIds' | 'addedIds' | 'departedAt' | 'arrivedAt'
>;

// Danach wird nicht mehr erinnert: sonst löste das Einschalten alte Fahrten des Tages aus.
const REMIND_FOR = 60;

// Minuten seit 1970 in Ortszeit, damit Fahrten über Mitternacht normal vergleichbar sind.
export const absoluteMinutes = (date: string, minutes: number) => Date.parse(`${date}T00:00:00Z`) / 60_000 + minutes;

// `now` wie absoluteMinutes. Die Fahrt-Nachricht kommt ab `lead` Minuten vorher, die Erinnerungen
// ab `late` Minuten nach der geplanten Abfahrt bzw. Ankunft.
export function dueKinds(trip: Trip, date: string, now: number, lead: number, late: number): MessageKind[] {
	const start = parseMinutes(trip.time);
	if (start == null) return [];
	const from = absoluteMinutes(date, start);
	const end = plannedEnd(trip);
	const out: MessageKind[] = [];
	const overdue = from + Math.max(late, 1);
	if (!trip.departedAt && now >= from - lead && now < overdue) out.push('trip');
	if (!trip.departedAt && now >= overdue && now < overdue + REMIND_FOR) out.push('late_departure');
	if (end != null && trip.departedAt && !trip.arrivedAt) {
		const to = absoluteMinutes(date, end);
		if (now >= to + late && now < to + late + REMIND_FOR) out.push('late_arrival');
	}
	return out;
}

// Von Hand im Testmodus: Erinnerungen ergeben nur vor der Abfahrt bzw. während der Fahrt Sinn.
export const canTest = (trip: Pick<Trip, 'departedAt' | 'arrivedAt'>, kind: MessageKind) =>
	kind === 'trip' || (kind === 'late_departure' ? !trip.departedAt : !!trip.departedAt && !trip.arrivedAt);

// Wer „Mitfahrende ändern“ darf: Fahrer:innen, ohne eingetragene Fahrer:in alle Mitfahrenden.
export const managesPassengers = (trip: Pick<Trip, 'driverIds' | 'personIds'>, personId: number) =>
	trip.driverIds.includes(personId) || (trip.driverIds.length === 0 && trip.personIds.includes(personId));

// Slack deutet &, < und > als Steuerzeichen (<!channel>, <@U…>, Links).
const esc = (s: string) => s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
const cut = (s: string, max: number) => (s.length > max ? `${s.slice(0, max - 1)}…` : s);

export interface Rendered {
	text: string;
	blocks: Record<string, unknown>[];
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
	const section = (text: string) => ({ type: 'section', text: { type: 'mrkdwn', text: cut(text, 2900) } });
	const by = (name?: string | null) => (name ? `, bestätigt von ${esc(name)}` : '');

	if (personId != null && !trip.personIds.includes(personId)) {
		const text = `${route}: Du bist für diese Fahrt nicht mehr eingeteilt.`;
		return { text, blocks: [section(esc(text))] };
	}

	const status = trip.arrivedAt
		? `:white_check_mark: Angekommen um ${clock(trip.arrivedAt)}${by(opts.arrivedBy)}`
		: trip.departedAt
			? `:minibus: Unterwegs seit ${clock(trip.departedAt)}${by(opts.departedBy)}`
			: 'Bitte bestätigt hier, sobald ihr losgefahren seid.';
	const reminder =
		kind === 'late_departure' && !trip.departedAt
			? ':alarm_clock: *Seid ihr schon losgefahren?* Die Abfahrt ist noch nicht bestätigt.'
			: kind === 'late_arrival' && trip.departedAt && !trip.arrivedAt
				? ':alarm_clock: *Seid ihr schon angekommen?* Die Ankunft ist noch nicht bestätigt.'
				: null;

	const detail = shuttleDetailText(trip, personId ?? -1, personId == null ? 'all' : trip.shuttleDetail, nameOf);
	const changes = [
		trip.missedIds.length ? `fehlt: ${names(trip.missedIds)}` : '',
		trip.addedIds.length ? `zusätzlich: ${names(trip.addedIds)}` : ''
	].filter(Boolean);

	const blocks: Record<string, unknown>[] = [];
	if (opts.note) blocks.push({ type: 'context', elements: [{ type: 'mrkdwn', text: cut(`:test_tube: ${esc(opts.note)}`, 2900) }] });
	if (reminder) blocks.push(section(reminder));
	blocks.push(section([`:minibus: *${esc(route)}*`, esc(trip.title), detail ? esc(detail) : ''].filter(Boolean).join('\n')));
	const links = trip.arrivedAt ? null : routeUrls(trip.location);
	if (links) blocks.push(section(`:round_pushpin: Ziel: ${esc(trip.location!.address ?? trip.location!.name)} · <${esc(links.apple)}|Apple Karten>`));
	if (changes.length) blocks.push(section(`${trip.personIds.length - trip.missedIds.length} von ${trip.personIds.length} dabei · ${esc(changes.join(' · '))}`));
	blocks.push(section(status));

	if (!trip.arrivedAt) {
		const button = (text: string, action_id: string, primary = false) => ({
			type: 'button',
			text: { type: 'plain_text', text },
			action_id,
			value: String(trip.id),
			...(primary ? { style: 'primary' } : {})
		});
		const elements = [trip.departedAt ? button('Angekommen', ACTIONS.arrived, true) : button('Losgefahren', ACTIONS.departed, true)];
		if (personId == null || managesPassengers(trip, personId)) elements.push(button('Mitfahrende ändern', ACTIONS.people));
		if (links) elements.push({ type: 'button', text: { type: 'plain_text', text: 'Route starten' }, action_id: ROUTE, url: links.google } as never);
		blocks.push({ type: 'actions', elements });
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

export function peopleModal(trip: Trip, roster: { id: number; name: string; busy: string | null }[]): Record<string, unknown> {
	const option = (id: number, label: string) => ({ text: { type: 'plain_text', text: cut(label, 75) }, value: String(id) });
	const names = new Map(roster.map((p) => [p.id, p.name]));
	const planned = trip.personIds.map((id) => option(id, names.get(id) ?? `#${id}`));
	// Schon Hinzugefügte bleiben wählbar, damit man sie wieder abwählen kann.
	const others = roster.filter((p) => !trip.personIds.includes(p.id) || trip.addedIds.includes(p.id));
	const groups: { label: object; options: ReturnType<typeof option>[] }[] = [];
	for (const [title, list] of [
		['Frei', others.filter((p) => !p.busy)],
		['Zur gleichen Zeit schon in einem anderen Shuttle', others.filter((p) => p.busy)]
	] as const)
		for (let i = 0; i < list.length; i += 100)
			groups.push({ label: { type: 'plain_text', text: title }, options: list.slice(i, i + 100).map((p) => option(p.id, p.busy ? `${p.name} (${p.busy})` : p.name)) });

	const pick = (block_id: string, text: string, placeholder: string, source: object, initial: object[]) => ({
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
	const chosen = (ids: number[], all: ReturnType<typeof option>[]) => all.filter((o) => ids.includes(Number(o.value)));
	const blocks: object[] = [
		{ type: 'section', text: { type: 'mrkdwn', text: `*${esc(cut(`${timeLabel(trip)} ${trip.locationLabel ?? trip.title}`.trim(), 2000))}*` } }
	];
	if (planned.length) blocks.push(pick('missed', 'Wer fehlt?', 'Niemand', { options: planned.slice(0, 100) }, chosen(trip.missedIds, planned.slice(0, 100))));
	if (groups.length) blocks.push(pick('added', 'Wer ist zusätzlich dabei?', 'Niemand', { option_groups: groups }, chosen(trip.addedIds, groups.flatMap((g) => g.options))));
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
