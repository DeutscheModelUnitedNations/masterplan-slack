// Fahrt-Nachrichten auf „live“: der Shuttle-Bot schreibt Mitfahrende sofort oder beim nächsten Takt an,
// sobald sich an einer Fahrt etwas ändert. Was ein KI-Assistent daran ändern will, muss deshalb erst in
// TMK-Bot freigegeben werden. Welche Fahrten ein Tool trifft, sagt es mit `riders` (mcpTool.ts).
import { and, eq, inArray, isNotNull, or, sql } from 'drizzle-orm';
import { timeLabel } from '#lib/types.ts';
import { db, schema } from '#api/db/db.ts';
import type { RiderTargets } from './mcpTool';

const { events, locations, people, scheduleDays, scheduleItems, shuttleMessages, trash, vehicles } =
	schema;

const idsOf = (v: unknown) => [v].flat().map(Number).filter(Number.isInteger);

// Ein Ort samt allem darunter: Unterorte zeigen seinen Namen und erben seine Adresse.
async function withChildren(ids: number[]): Promise<number[]> {
	const rows = await db.select({ id: locations.id, parentId: locations.parentId }).from(locations);
	const out = new Set(ids);
	for (let size = 0; size !== out.size;) {
		size = out.size;
		for (const r of rows) if (r.parentId != null && out.has(r.parentId)) out.add(r.id);
	}
	return [...out];
}

/** Ob die Änderung an einer Fahrt hängt, zu der gerade echte Slack-Nachrichten gehen. */
export async function reachesRiders(t: RiderTargets): Promise<boolean> {
	const live = eq(events.shuttleSlack, 'live');
	const places = await withChildren(idsOf(t.locations ?? []));
	// Fahrzeuge, Orte und Einstellungen betreffen alle Fahrten: nur was noch ansteht, zählt.
	const upcoming = or(
		sql`${scheduleDays.date} is null`,
		sql`${scheduleDays.date} >= current_date - 1`
	);
	const [trip] = await db
		.select({ id: scheduleItems.id })
		.from(scheduleItems)
		.innerJoin(events, eq(events.id, scheduleItems.eventId))
		.innerJoin(scheduleDays, eq(scheduleDays.id, scheduleItems.dayId))
		.where(
			and(
				// Schon Verschicktes folgt dem Stand auch nach dem Ausschalten noch einen Tag (shuttleBot.ts).
				or(
					live,
					sql`exists (select 1 from ${shuttleMessages} m where m.item_id = ${scheduleItems.id} and m.person_id is not null and m.created_at >= now() - interval '24 hours')`
				),
				isNotNull(scheduleItems.fromLocationId),
				or(
					inArray(scheduleItems.id, idsOf(t.items ?? [])),
					inArray(scheduleItems.dayId, idsOf(t.days ?? [])),
					and(
						upcoming,
						or(
							inArray(scheduleItems.vehicleId, idsOf(t.vehicles ?? [])),
							inArray(scheduleItems.locationId, places),
							inArray(scheduleItems.fromLocationId, places),
							inArray(scheduleItems.eventId, idsOf(t.event ?? []))
						)
					)
				)
			)
		)
		.limit(1);
	if (trip) return true;
	const [day] = await db
		.select({ id: scheduleDays.id })
		.from(scheduleDays)
		.innerJoin(events, eq(events.id, scheduleDays.eventId))
		.where(and(live, inArray(scheduleDays.id, idsOf(t.newTripOn ?? []))))
		.limit(1);
	if (day) return true;
	// Personen im Papierkorb gehören zu keiner Veranstaltung: dann zählt jede des Jahrgangs.
	const [restored] = await db
		.select({ id: trash.id })
		.from(trash)
		.innerJoin(
			events,
			sql`${events.id} = ${trash.eventId} or (${trash.eventId} is null and ${events.editionId} = ${trash.editionId})`
		)
		.where(and(live, inArray(trash.id, idsOf(t.trash ?? []))))
		.limit(1);
	return !!restored;
}

const ACTIONS: Record<string, string> = {
	createItem: 'Neue Fahrt',
	updateItem: 'Programmpunkt ändern',
	deleteItem: 'Programmpunkt löschen',
	setAssignment: 'Einteilung ändern',
	splitTrip: 'Fahrt aufteilen',
	syncSplit: 'Änderung für die anderen Teilfahrten übernehmen',
	setShuttleDeparted: 'Abfahrt melden',
	setShuttleArrived: 'Ankunft melden',
	setShuttleDelay: 'Verspätung melden',
	setShuttleMissed: 'Nicht mitgefahren',
	setShuttlePassenger: 'Mitfahrende ändern',
	setShuttleLateMinutes: 'Erinnerung bei Verspätung ändern',
	updateVehicle: 'Fahrzeug ändern',
	deleteVehicle: 'Fahrzeug löschen',
	updateLocation: 'Ort ändern',
	deleteLocation: 'Ort löschen',
	setLocationParent: 'Übergeordneten Ort ändern',
	updateDay: 'Tag ändern',
	deleteDay: 'Tag löschen',
	restoreFromTrash: 'Aus dem Papierkorb wiederherstellen'
};
const LABELS: Record<string, string> = {
	title: 'Titel',
	time: 'Beginn',
	endTime: 'Ende',
	timeNote: 'Zeit-Hinweis',
	minutes: 'Minuten',
	shift: 'Verschiebung in Minuten',
	fields: 'Felder',
	departed: 'losgefahren',
	arrived: 'angekommen',
	missed: 'fehlt',
	assigned: 'dabei',
	driver: 'fährt',
	all: 'alle Teilfahrten',
	name: 'Name',
	address: 'Adresse',
	seats: 'Sitzplätze',
	label: 'Bezeichnung',
	date: 'Datum',
	info: 'Hinweis',
	chore: 'Aufgabe'
};

/** Eine Änderung an Fahrten in Worten, mit Namen statt ids, für die Freigabe-Seite. */
export async function describeChange(tool: string, args: Record<string, unknown>): Promise<string> {
	const named = async (
		table: typeof people | typeof locations | typeof vehicles,
		v: unknown
	): Promise<string> => {
		const rows = await db
			.select({ name: table.name })
			.from(table)
			.where(inArray(table.id, idsOf(v)));
		return rows.map((r) => r.name).join(', ') || '–';
	};
	const dayNames = async (v: unknown) =>
		(
			await db
				.select({ label: scheduleDays.label })
				.from(scheduleDays)
				.where(inArray(scheduleDays.id, idsOf(v)))
		)
			.map((r) => r.label)
			.join(', ') || '–';
	const subject = async (): Promise<string> => {
		const id = args.itemId ?? args.id;
		if (id == null) return '';
		if (tool.includes('Vehicle')) return named(vehicles, id);
		if (tool.includes('Location')) return named(locations, id);
		if (tool.includes('Day')) return dayNames(id);
		if (tool === 'restoreFromTrash')
			return (
				(
					await db
						.select()
						.from(trash)
						.where(inArray(trash.id, idsOf(id)))
				)[0]?.label ?? 'unbekannt'
			);
		const [item] = await db
			.select()
			.from(scheduleItems)
			.where(inArray(scheduleItems.id, idsOf(id)));
		if (!item) return 'unbekannt';
		const hhmm = (t: string | null) => t?.slice(0, 5) ?? null;
		return `${timeLabel({ ...item, time: hhmm(item.time), endTime: hhmm(item.endTime) })} ${item.title}`.trim();
	};
	const parts = args.parts as { vehicleId?: number | null; personIds: number[] }[] | undefined;
	const persons = args.people as { id: number }[] | null | undefined;
	const about = await subject();
	const details = [
		...Object.entries(args)
			.filter(([k, v]) => LABELS[k] && v != null && v !== '')
			.map(([k, v]) => `${LABELS[k]}: ${v === true ? 'ja' : v === false ? 'nein' : v}`),
		args.dayIds != null ? `Tag: ${await dayNames(args.dayIds)}` : '',
		tool === 'updateItem' ? `Tag: ${await dayNames(args.dayId)}` : '',
		args.fromLocationId != null ? `Start: ${await named(locations, args.fromLocationId)}` : '',
		args.locationId != null ? `Ziel: ${await named(locations, args.locationId)}` : '',
		'parentId' in args ? `gehört zu: ${await named(locations, args.parentId ?? [])}` : '',
		args.vehicleId != null ? `Fahrzeug: ${await named(vehicles, args.vehicleId)}` : '',
		args.personId != null ? `Person: ${await named(people, args.personId)}` : '',
		persons
			? `Personen: ${await named(
					people,
					persons.map((p) => p.id)
				)}`
			: '',
		...(await Promise.all(
			(parts ?? []).map(
				async (p) =>
					`${p.vehicleId == null ? 'ohne Fahrzeug' : await named(vehicles, p.vehicleId)}: ${await named(people, p.personIds)}`
			)
		))
	].filter(Boolean);
	return [`${ACTIONS[tool] ?? tool}${about ? ` „${about}“` : ''}`, details.join('; ')]
		.filter(Boolean)
		.join(' – ');
}
