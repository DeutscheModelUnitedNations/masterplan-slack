import { sql } from 'drizzle-orm';
import {
	boolean,
	check,
	date,
	doublePrecision,
	foreignKey,
	index,
	integer,
	jsonb,
	pgEnum,
	smallint,
	snakeCase,
	text,
	time,
	timestamp,
	unique,
	uuid,
	type AnyPgColumn
} from 'drizzle-orm/pg-core';
import type { PlanRow } from '../../lib/planChanges';
import type { Presence } from '../../lib/presence';
import type { VehicleIcon } from '../../lib/types';

export type TrashKind = 'item' | 'person' | 'location' | 'group';

// Projekt: bestimmt Akzentfarbe, Logo und Slack-Workspace (siehe PROJECTS in #lib/types).
export const project = pgEnum('project', ['dmun', 'munsh', 'munbw']);
// Art der Veranstaltung innerhalb eines Jahrgangs.
export const eventKind = pgEnum('event_kind', ['konferenz', 'vbt', 'epl']);
// Reichweite von Gruppen und Orten: nur die eigene Veranstaltung, der ganze Jahrgang oder - nur
// Orte - alle Jahrgänge des Projekts.
export const scope = pgEnum('scope', ['event', 'year', 'project']);
// Was die Slack-Nachricht zu einem Shuttle zusätzlich nennt (siehe SHUTTLE_DETAILS in #lib/shuttles).
export const shuttleDetail = pgEnum('shuttle_detail', ['line', 'driver', 'roles', 'all']);
// Automatische Slack-Nachrichten zu Shuttles: aus, nur in den Test-Channel oder echt per DM.
export const shuttleSlack = pgEnum('shuttle_slack', ['off', 'test', 'live']);
export const shuttleMessageKind = pgEnum('shuttle_message_kind', [
	'trip',
	'late_departure',
	'late_arrival'
]);

const id = () => integer().primaryKey().generatedAlwaysAsIdentity();
const lowercase = (name: string, column: { name: string } & object) =>
	check(name, sql`${column} = lower(${column})`);

// Jahrgang = Projekt + Jahr (z. B. MUNBW 2027). VBT, Konferenz und EPL eines Jahrgangs teilen sich
// Personen und Rollen-Zuweisungen. Entsteht mit seiner ersten Veranstaltung und verschwindet mit der
// letzten (siehe services/events.ts).
export const editions = snakeCase.table(
	'editions',
	{
		id: id(),
		project: project().notNull(),
		year: smallint().notNull()
	},
	(t) => [
		unique('editions_project_year').on(t.project, t.year),
		check('editions_year', sql`${t.year} between 2000 and 2100`)
	]
);

// Eine Veranstaltung (Konferenz, VBT, EPL-WE) eines Jahrgangs. Der Name ist optional - ohne wird
// er aus Projekt, Jahr und Art gebildet (eventLabel in #lib/types).
export const events = snakeCase.table(
	'events',
	{
		id: id(),
		editionId: integer()
			.notNull()
			.references(() => editions.id, { onDelete: 'restrict' }),
		kind: eventKind().notNull(),
		name: text(),
		// Warnung, wenn ein Shuttle so viele Minuten nach Beginn nicht losgefahren bzw. nach Ende nicht angekommen ist.
		shuttleLateMinutes: smallint().notNull().default(10),
		shuttleSlack: shuttleSlack().notNull().default('off'),
		// So viele Minuten vor der Abfahrt kommt die Nachricht
		shuttleSlackLead: smallint().notNull().default(10),
		// Channel-ID für Meldungen ans Orga-Team (verspätet, fehlt, am falschen Ort); null = keine
		shuttleAlertChannel: text(),
		// Getränkeliste geschlossen: keine Striche mehr, nur noch abrechnen
		drinksClosedAt: timestamp({ withTimezone: true })
	},
	(t) => [index('events_edition').on(t.editionId)]
);

// Personen gehören zum Jahrgang, nicht zur einzelnen Veranstaltung. Die E-Mail ist der einzige
// Schlüssel fürs Login ("Mein Plan") - klein geschrieben, damit der Vergleich nicht an Groß-/
// Kleinschreibung scheitert.
export const people = snakeCase.table(
	'people',
	{
		id: id(),
		editionId: integer()
			.notNull()
			.references(() => editions.id, { onDelete: 'cascade' }),
		name: text().notNull(),
		email: text(),
		// Wann die Person da ist, je Veranstaltung: { [eventId]: Presence[] } (#lib/presence). Fehlt die
		// Veranstaltung oder ist die Liste leer = immer da. Gelesen und ersetzt wird je Veranstaltung im Ganzen.
		presences: jsonb().$type<Record<string, Presence[]>>().notNull().default({}),
		// „Kann/Will nicht fahren“: am Steuer eines Shuttles gibt es dann eine Warnung
		noDriving: boolean().notNull().default(false),
		// Bestätigtes Slack-Konto: von Hand gewählt oder nach echtem Versand an einen sicheren Treffer.
		// Gilt nur im genannten Workspace und geht vor jedem Raten; endet, wenn sich die E-Mail ändert.
		slackId: text(),
		slackWorkspace: text()
	},
	(t) => [
		unique('people_edition_name').on(t.editionId, t.name),
		unique('people_edition_email').on(t.editionId, t.email),
		index('people_email').on(t.email),
		lowercase('people_email_lowercase', t.email)
	]
);

export const scheduleDays = snakeCase.table(
	'schedule_days',
	{
		id: id(),
		eventId: integer()
			.notNull()
			.references(() => events.id, { onDelete: 'cascade' }),
		label: text().notNull(),
		// ISO-Datum als String - kein Date-Objekt, das sich mit der Server-Zeitzone verschiebt.
		date: date({ mode: 'string' }),
		sortOrder: integer().notNull().default(0),
		// Planungsmodus: nur das Orga-Team sieht den Tag, nicht „Mein Plan“; nichts geht an die Eingeteilten
		planning: boolean().notNull().default(false)
	},
	// Ziel des zusammengesetzten Fremdschlüssels von schedule_items
	(t) => [unique('schedule_days_id_event').on(t.id, t.eventId)]
);

export const locations = snakeCase.table(
	'locations',
	{
		id: id(),
		eventId: integer()
			.notNull()
			.references(() => events.id, { onDelete: 'cascade' }),
		name: text().notNull(),
		scope: scope().notNull().default('event'),
		lat: doublePrecision(),
		lng: doublePrecision(),
		// Postanschrift für Anzeige und Routenführung („Mein Plan“); ohne eigene gilt die des Eltern-Orts.
		address: text(),
		// Übergeordneter Ort (Landtag › Plenarsaal), beliebig tief. Gelöschter Eltern-Ort macht die
		// Kinder zu obersten Orten statt sie mitzulöschen. Zyklen und Reichweite prüft services/places.ts.
		parentId: integer().references((): AnyPgColumn => locations.id, { onDelete: 'set null' })
	},
	(t) => [index('locations_event').on(t.eventId), index('locations_parent').on(t.parentId)]
);

// event_id steht doppelt (auch am Tag), damit Zugriffsregeln ohne Umweg über den Tag filtern
// können. Der zusammengesetzte Fremdschlüssel hält beide gleich.
export const scheduleItems = snakeCase.table(
	'schedule_items',
	{
		id: id(),
		dayId: integer().notNull(),
		eventId: integer()
			.notNull()
			.references(() => events.id, { onDelete: 'cascade' }),
		// null = ohne Uhrzeit; timeNote ("danach", "open end") wird statt/neben der Zeit angezeigt
		time: time({ precision: 0 }),
		endTime: time({ precision: 0 }),
		timeNote: text(),
		title: text().notNull(),
		locationId: integer().references(() => locations.id, { onDelete: 'set null' }),
		// Gesetzt = Shuttle von hier nach locationId. Wo eine Person ist, ergibt sich aus ihren Shuttles.
		fromLocationId: integer().references(() => locations.id, { onDelete: 'set null' }),
		// Nur bei Shuttles: welches Fahrzeug fährt (Sitzplätze, Kennzeichen)
		vehicleId: integer().references((): AnyPgColumn => vehicles.id, { onDelete: 'set null' }),
		// Aufgeteilte Fahrt: alle Teilfahrten tragen dieselbe Nummer (id der ursprünglichen Fahrt, ohne
		// Fremdschlüssel, weil die gelöscht werden darf). Locker verbunden, siehe services/split.ts.
		splitId: integer(),
		shuttleDetail: shuttleDetail().notNull().default('all'),
		// Shuttle-Status mit Login-E-Mail, wer getippt hat (zum Nachvollziehen und Zurücknehmen).
		departedAt: timestamp({ withTimezone: true }),
		departedBy: text(),
		arrivedAt: timestamp({ withTimezone: true }),
		arrivedBy: text(),
		// Gemeldete Verspätung; verschiebt erwartete Abfahrt (bzw. unterwegs nur die Ankunft), nicht den Plan.
		delayMinutes: smallint().notNull().default(0),
		// Letzte Änderung (Login-E-Mail) für den Hinweis, wenn zwei gleichzeitig bearbeiten. Kein Verlauf.
		updatedAt: timestamp({ withTimezone: true }),
		updatedBy: text(),
		teamInfo: boolean().notNull().default(false),
		// Hinweis (FYI) statt Termin: zählt nicht für Warnungen und „Jetzt / Als Nächstes“. In Excel ein „*“ vor dem Titel.
		info: boolean().notNull().default(false),
		// Aufgabe (Spülen, Kochen …): ein Termin, der je Person mitgezählt wird. In Excel ein „#“ vor dem Titel.
		chore: boolean().notNull().default(false),
		// Mindestbesetzung bei Terminen und Aufgaben; null = egal. Bei Shuttles zählen die Plätze.
		needed: smallint(),
		sortOrder: integer().notNull().default(0)
	},
	(t) => [
		foreignKey({
			name: 'schedule_items_day',
			columns: [t.dayId, t.eventId],
			foreignColumns: [scheduleDays.id, scheduleDays.eventId]
		}).onDelete('cascade'),
		index('schedule_items_day').on(t.dayId),
		index('schedule_items_event').on(t.eventId)
	]
);

export const scheduleAssignments = snakeCase.table(
	'schedule_assignments',
	{
		// Eigene id statt zusammengesetztem Schlüssel: rumble braucht eine einzelne Schlüsselspalte.
		id: id(),
		itemId: integer()
			.notNull()
			.references(() => scheduleItems.id, { onDelete: 'cascade' }),
		personId: integer()
			.notNull()
			.references(() => people.id, { onDelete: 'cascade' }),
		// Nur bei Shuttles: fährt (eine:r von mehreren Fahrer*innen). Fahrer*innen ziehen mit um wie Mitfahrende.
		driver: boolean().notNull().default(false),
		// Nur bei Terminen und Hinweisen (keine Shuttles): verantwortlich, sieht jede*r Eingeteilte.
		responsible: boolean().notNull().default(false),
		// Shuttle: „nicht mitgefahren“ - die Person bleibt, wo sie war.
		missed: boolean().notNull().default(false),
		// Shuttle: nachträglich über „Person hinzufügen“ dazugekommen (nicht im Ablaufplan eingeplant)
		addedLive: boolean().notNull().default(false)
	},
	(t) => [
		unique('schedule_assignments_item_person').on(t.itemId, t.personId),
		index('schedule_assignments_person').on(t.personId)
	]
);

// Wo eine Person einen Tag beginnt (z. B. ihr Hotel). Ohne Eintrag gilt, wo sie am Vortag aufgehört
// hat (siehe #lib/positions).
export const personDayStarts = snakeCase.table(
	'person_day_starts',
	{
		id: id(),
		personId: integer()
			.notNull()
			.references(() => people.id, { onDelete: 'cascade' }),
		dayId: integer()
			.notNull()
			.references(() => scheduleDays.id, { onDelete: 'cascade' }),
		locationId: integer()
			.notNull()
			.references(() => locations.id, { onDelete: 'cascade' })
	},
	(t) => [
		unique('person_day_starts_person_day').on(t.personId, t.dayId),
		index('person_day_starts_day').on(t.dayId)
	]
);

export const groups = snakeCase.table(
	'groups',
	{
		id: id(),
		eventId: integer()
			.notNull()
			.references(() => events.id, { onDelete: 'cascade' }),
		name: text().notNull(),
		scope: scope().notNull().default('event')
	},
	(t) => [
		unique('groups_event_name').on(t.eventId, t.name),
		check('groups_scope', sql`${t.scope} <> 'project'`)
	]
);

export const groupMembers = snakeCase.table(
	'group_members',
	{
		id: id(),
		groupId: integer()
			.notNull()
			.references(() => groups.id, { onDelete: 'cascade' }),
		personId: integer()
			.notNull()
			.references(() => people.id, { onDelete: 'cascade' })
	},
	(t) => [
		unique('group_members_group_person').on(t.groupId, t.personId),
		index('group_members_person').on(t.personId)
	]
);

// Verschickte Slack-Nachrichten zu Shuttles. Die Zeile entsteht vor dem Senden: der eindeutige
// Schlüssel verhindert Doppeltes, ts/channel braucht es zum späteren Aktualisieren.
export const shuttleMessages = snakeCase.table(
	'shuttle_messages',
	{
		id: id(),
		itemId: integer()
			.notNull()
			.references(() => scheduleItems.id, { onDelete: 'cascade' }),
		// null = eine Nachricht für alle im Test-Channel
		personId: integer().references(() => people.id, { onDelete: 'cascade' }),
		kind: shuttleMessageKind().notNull(),
		workspace: text().notNull(),
		channel: text(),
		ts: text(),
		// Zuletzt gesendeter Inhalt - geändert wird nur, was sich unterscheidet
		content: text(),
		createdAt: timestamp({ withTimezone: true }).notNull().defaultNow()
	},
	(t) => [
		unique('shuttle_messages_item_person_kind').on(t.itemId, t.personId, t.kind).nullsNotDistinct(),
		index('shuttle_messages_created').on(t.createdAt)
	]
);

// Zuletzt per Slack verschickter Tagesplan je Person - Grundlage für „Nur Änderungen“. Test-Versand
// zählt getrennt, damit er den Stand der echten Empfänger nicht verfälscht.
export const sentPlans = snakeCase.table(
	'sent_plans',
	{
		id: id(),
		personId: integer()
			.notNull()
			.references(() => people.id, { onDelete: 'cascade' }),
		dayId: integer()
			.notNull()
			.references(() => scheduleDays.id, { onDelete: 'cascade' }),
		test: boolean().notNull(),
		rows: jsonb().$type<PlanRow[]>().notNull(),
		sentAt: timestamp({ withTimezone: true }).notNull().defaultNow()
	},
	(t) => [
		unique('sent_plans_person_day_test').on(t.personId, t.dayId, t.test),
		index('sent_plans_day').on(t.dayId)
	]
);

// Schon ans Orga-Team gemeldet, damit jede Meldung nur einmal kommt.
export const shuttleAlerts = snakeCase.table(
	'shuttle_alerts',
	{
		id: id(),
		eventId: integer()
			.notNull()
			.references(() => events.id, { onDelete: 'cascade' }),
		key: text().notNull()
	},
	(t) => [unique('shuttle_alerts_event_key').on(t.eventId, t.key)]
);

// Kalender-Abo für „Mein Plan“: ein geheimer Link je Person. Gespeichert wird nur der Hash des Links;
// er gilt nur, solange die Person dieselbe E-Mail hat (siehe services/calendar.ts).
export const calendarLinks = snakeCase.table('calendar_links', {
	id: id(),
	personId: integer()
		.notNull()
		.unique()
		.references(() => people.id, { onDelete: 'cascade' }),
	tokenHash: text().notNull().unique(),
	email: text().notNull(),
	createdAt: timestamp({ withTimezone: true }).notNull().defaultNow()
});

// Fahrzeuge einer Veranstaltung für Shuttles. Sitzplätze zählen alle Eingeteilten, auch Fahrer*innen.
export const vehicles = snakeCase.table(
	'vehicles',
	{
		id: id(),
		eventId: integer()
			.notNull()
			.references(() => events.id, { onDelete: 'cascade' }),
		name: text().notNull(),
		seats: smallint().notNull(),
		plate: text(),
		// Mietzeitraum als Ortszeit „2026-03-09T10:00“ (wie <input type="datetime-local">, als Text
		// vergleichbar, ohne Zeitzonen); leer = unbegrenzt
		availableFrom: text(),
		availableUntil: text(),
		// Schlüssel aus VEHICLE_ICONS (#lib/types)
		icon: text().$type<VehicleIcon>().notNull().default('van')
	},
	(t) => [
		index('vehicles_event').on(t.eventId),
		check('vehicles_seats', sql`${t.seats} between 1 and 99`),
		check(
			'vehicles_available',
			sql`${t.availableFrom} is null or ${t.availableUntil} is null or ${t.availableFrom} < ${t.availableUntil}`
		)
	]
);

// Stummgeschaltete Lagebild-Warnungen. Der Schlüssel enthält die beteiligten Daten (siehe
// #lib/positions) - ändern die sich, ist die Warnung neu und wieder sichtbar.
export const mutedWarnings = snakeCase.table(
	'muted_warnings',
	{
		id: id(),
		eventId: integer()
			.notNull()
			.references(() => events.id, { onDelete: 'cascade' }),
		key: text().notNull(),
		mutedBy: text(),
		mutedAt: timestamp({ withTimezone: true }).notNull().defaultNow()
	},
	(t) => [unique('muted_warnings_event_key').on(t.eventId, t.key)]
);

// Rollen = Bündel von Berechtigungen (siehe #lib/permissions). Der Global Admin steht nicht hier,
// sondern kommt aus ADMIN_EMAILS.
export const roles = snakeCase.table('roles', {
	id: id(),
	name: text().notNull().unique('roles_name'),
	permissions: text()
		.array()
		.notNull()
		.default(sql`'{}'`)
});

// edition_id NULL = für alle Veranstaltungen.
export const roleAssignments = snakeCase.table(
	'role_assignments',
	{
		id: id(),
		email: text().notNull(),
		roleId: integer()
			.notNull()
			.references(() => roles.id, { onDelete: 'cascade' }),
		editionId: integer().references(() => editions.id, { onDelete: 'cascade' })
	},
	(t) => [
		unique('role_assignments_unique').on(t.email, t.roleId, t.editionId).nullsNotDistinct(),
		index('role_assignments_email').on(t.email),
		lowercase('role_assignments_email_lowercase', t.email)
	]
);

// Konto beim Login-Anbieter (sub) → bestätigte E-Mail, aus dem letzten Login (services/accounts.ts).
export const accounts = snakeCase.table(
	'accounts',
	{
		sub: text().primaryKey(),
		email: text().notNull().unique(),
		seenAt: timestamp({ withTimezone: true }).notNull().defaultNow()
	},
	(t) => [lowercase('accounts_email_lowercase', t.email)]
);

// KI-Assistenten (MCP, siehe src/api/mcp/auth.ts): mit welchem Assistenten (Client bei GUARD) eine Person
// arbeitet. blocked = von ihr getrennt; die Zeile bleibt, damit neue Tokens nichts daran ändern.
export const mcpConnections = snakeCase.table(
	'mcp_connections',
	{
		id: id(),
		email: text().notNull(),
		clientId: text().notNull(),
		name: text().notNull(),
		blocked: boolean().notNull().default(false),
		createdAt: timestamp({ withTimezone: true }).notNull().defaultNow(),
		lastUsedAt: timestamp({ withTimezone: true }).notNull().defaultNow()
	},
	(t) => [
		unique('mcp_connections_unique').on(t.email, t.clientId),
		lowercase('mcp_connections_email_lowercase', t.email)
	]
);

// Protokoll jedes Aufrufs, je Jahrgang (lesen: eigene Aufrufe mit ai.use, alle mit ai.log). Die
// Argumente enthalten keine Personendaten - die Tools nehmen keine an.
export const mcpCalls = snakeCase.table(
	'mcp_calls',
	{
		id: id(),
		editionId: integer()
			.notNull()
			.references(() => editions.id, { onDelete: 'cascade' }),
		eventId: integer(),
		email: text().notNull(),
		client: text().notNull(),
		tool: text().notNull(),
		arguments: jsonb().$type<Record<string, unknown>>().notNull(),
		outcome: text().$type<'ok' | 'refused' | 'error'>().notNull(),
		message: text(),
		at: timestamp({ withTimezone: true }).notNull().defaultNow()
	},
	(t) => [index('mcp_calls_edition_at').on(t.editionId, t.at)]
);

// Freigaben: was ein KI-Assistent anstößt und Teammitglieder direkt erreicht (echte Slack-DMs, Tag
// sichtbar machen), passiert erst, wenn die Person, die ihn verbunden hat, es in TMK-Bot freigibt -
// mit ihrer eigenen Sitzung, nicht über den Assistenten. Die id steht im Link, daher zufällig.
export const mcpApprovals = snakeCase.table('mcp_approvals', {
	id: uuid().primaryKey().defaultRandom(),
	eventId: integer()
		.notNull()
		.references(() => events.id, { onDelete: 'cascade' }),
	email: text().notNull(),
	client: text().notNull(),
	tool: text().notNull(),
	arguments: jsonb().$type<Record<string, unknown>>().notNull(),
	summary: text().notNull(),
	// Bei Slack-Versand: wer die Nachricht bekäme (die Seite zeigt die Namen)
	personIds: integer().array(),
	createdAt: timestamp({ withTimezone: true }).notNull().defaultNow(),
	expiresAt: timestamp({ withTimezone: true }).notNull(),
	decision: text().$type<'approved' | 'rejected'>(),
	decidedAt: timestamp({ withTimezone: true }),
	result: jsonb()
});

// Papierkorb: gelöschte Programmpunkte, Personen, Orte und Gruppen samt ihren Verknüpfungen
// (Einteilungen, Gruppen, Startorte …), 30 Tage wiederherstellbar - mit der alten id. Rechte gelten in
// der Veranstaltung, der es gehörte, bei Personen im Jahrgang.
export const trash = snakeCase.table(
	'trash',
	{
		id: id(),
		editionId: integer()
			.notNull()
			.references(() => editions.id, { onDelete: 'cascade' }),
		// Veranstaltung, der es gehört; bei Personen leer (sie gehören zum Jahrgang)
		eventId: integer().references(() => events.id, { onDelete: 'cascade' }),
		kind: text().$type<TrashKind>().notNull(),
		entityId: integer().notNull(),
		label: text().notNull(),
		data: jsonb().$type<Record<string, unknown>>().notNull(),
		deletedBy: text(),
		deletedAt: timestamp({ withTimezone: true }).notNull().defaultNow()
	},
	(t) => [index('trash_edition').on(t.editionId, t.deletedAt)]
);

// Verlauf: wer hat wann was geändert, als kurzer Satz je Änderung. Bleibt nach dem Löschen stehen.
export const history = snakeCase.table(
	'history',
	{
		id: id(),
		editionId: integer()
			.notNull()
			.references(() => editions.id, { onDelete: 'cascade' }),
		// Veranstaltung, der es gehört; bei Personen leer (sie gehören zum Jahrgang)
		eventId: integer().references(() => events.id, { onDelete: 'cascade' }),
		kind: text().$type<TrashKind>().notNull(),
		entityId: integer().notNull(),
		text: text().notNull(),
		// Nur bei Programmpunkten: der Stand vor der Änderung ({ item, assignments }), zum Zurücksetzen
		before: jsonb(),
		by: text(),
		at: timestamp({ withTimezone: true }).notNull().defaultNow()
	},
	(t) => [index('history_entity').on(t.kind, t.entityId, t.at)]
);

// ---- Getränkeliste (services/drinks.ts) ----
export const drinks = snakeCase.table(
	'drinks',
	{
		id: id(),
		eventId: integer()
			.notNull()
			.references(() => events.id, { onDelete: 'cascade' }),
		name: text().notNull(),
		// kostenlos; sonst zum Selbstzahlen, der Preis darf nachkommen
		free: boolean().notNull().default(false),
		priceCents: integer(),
		// steht in „Mein Plan“ zum Antippen
		available: boolean().notNull().default(true)
	},
	(t) => [unique('drinks_name').on(t.eventId, t.name)]
);

// Ein Strich je Zeile
export const drinkStrokes = snakeCase.table(
	'drink_strokes',
	{
		id: id(),
		// Kein cascade: Eine Sorte mit Strichen lässt sich nicht löschen; deleteEvent räumt die Striche selbst weg.
		drinkId: integer()
			.notNull()
			.references(() => drinks.id),
		personId: integer()
			.notNull()
			.references(() => people.id, { onDelete: 'cascade' }),
		// Wer den Strich gemacht hat; byName nur, wenn für jemand anderes (bleibt, wenn die Person gelöscht wird)
		byId: integer().references(() => people.id, { onDelete: 'set null' }),
		byName: text(),
		createdAt: timestamp({ withTimezone: true }).notNull().defaultNow()
	},
	(t) => [index('drink_strokes_drink').on(t.drinkId), index('drink_strokes_person').on(t.personId)]
);
