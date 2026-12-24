import type { Presence } from './presence';
import { count } from './utils/count';

export type Workspace = 'DMUN' | 'MUN-SH' | 'MUNBW';

export const WORKSPACES: Workspace[] = ['DMUN', 'MUN-SH', 'MUNBW'];

export interface SlackStatus {
	connected: boolean;
	team: string | null;
	user: string | null;
	age: string | null;
	workspace: Workspace;
}

export interface SlackUser {
	id: string;
	realName: string;
	// Eindeutig für die Auswahl: bei gleichen Namen mit E-Mail dahinter
	label: string;
}

export type MatchQuality = 'good' | 'weak' | 'poor';

export interface MessageEntry {
	personId: number;
	// Nur bei „Nur Änderungen“: 'changes', oder 'new' = noch nie gesendet, deshalb der ganze Plan
	kind: 'plan' | 'changes' | 'new';
	// Stand des Plans in dieser Nachricht (PlanRow[] als JSON), geht beim Senden zurück
	plan: string;
	personName: string;
	// Vorgeschlagener Empfänger: über die hinterlegte E-Mail, sonst der ähnlichste Name
	slackId: string | null;
	nameSlack: string | null;
	// saved = bestätigtes Konto an der Person (siehe people.slackId)
	matchedBy: 'saved' | 'email' | 'name';
	matchScore: number;
	matchQuality: MatchQuality;
	nItems: number;
	include: boolean;
	messageHead: string;
	messageBody: string;
}

// Projekt (DMUN e.V. und seine Konferenzen) bestimmt Akzentfarbe, Logo und den Slack-Workspace.
export type Project = 'dmun' | 'munsh' | 'munbw';
export const PROJECTS: { id: Project; label: string; workspace: Workspace }[] = [
	{ id: 'dmun', label: 'DMUN', workspace: 'DMUN' },
	{ id: 'munsh', label: 'MUN-SH', workspace: 'MUN-SH' },
	{ id: 'munbw', label: 'MUNBW', workspace: 'MUNBW' }
];
export const projectLabel = (p: Project) => PROJECTS.find((x) => x.id === p)?.label ?? p;
export const workspaceOf = (p: Project) => PROJECTS.find((x) => x.id === p)?.workspace ?? 'DMUN';

// Art der Veranstaltung innerhalb eines Jahrgangs.
export type EventKind = 'konferenz' | 'vbt' | 'epl';
export const EVENT_KINDS: { id: EventKind; label: string; long: string }[] = [
	{ id: 'konferenz', label: 'Konferenz', long: 'Konferenz' },
	{ id: 'vbt', label: 'VBT', long: 'Vorbereitungswochenende' },
	{ id: 'epl', label: 'EPL-WE', long: 'EPL-Wochenende' }
];

// Eine Veranstaltung (z. B. MUN-SH 2027 VBT) gehört zu genau einem Jahrgang (Projekt + Jahr).
// VBT, Konferenz und EPL eines Jahrgangs teilen sich Personen und Rollen-Zuweisungen.
export interface Event {
	id: number;
	editionId: number;
	project: Project;
	year: number;
	kind: EventKind;
	// Eigener Name, nur für Sonderfälle - sonst gilt eventLabel().
	name: string | null;
}

// "MUNBW 2027" - der Jahrgang.
export function editionLabel(e: Pick<Event, 'project' | 'year'>): string {
	return `${projectLabel(e.project)} ${e.year}`;
}

// Anzeigename: eigener Name oder "MUNBW 2027" / "MUNBW 2027 VBT".
export function eventLabel(e: Pick<Event, 'project' | 'year' | 'kind' | 'name'>): string {
	if (e.name?.trim()) return e.name.trim();
	const kind =
		e.kind === 'konferenz' ? '' : ` ${EVENT_KINDS.find((k) => k.id === e.kind)?.label ?? ''}`;
	return `${editionLabel(e)}${kind}`;
}

export interface Person {
	id: number;
	editionId: number;
	name: string;
	// Einziger Schlüssel fürs Login: nur wer hier genau seine Login-E-Mail hinterlegt hat, sieht
	// diesen Zeitplan - siehe findPeopleForEmail(). Immer klein geschrieben.
	email: string | null;
	// Zeiträume, in denen die Person in der gewählten Veranstaltung da ist; leer = immer
	presences: Presence[];
	// „Kann/Will nicht fahren“
	noDriving: boolean;
	// Wie KI-Assistenten die Person nennen („Person K7QM2“); null, wenn MCP aus ist
	alias?: string | null;
	// Bestätigtes Slack-Konto (siehe Schema), nur im genannten Workspace
	slackId?: string | null;
	slackWorkspace?: string | null;
}

// Fahrzeug für Shuttles; seats zählt alle Eingeteilten
export interface Vehicle {
	id: number;
	eventId: number;
	name: string;
	seats: number;
	plate: string | null;
	// Mietzeitraum, Ortszeit „2026-03-09T10:00“; null = unbegrenzt
	availableFrom: string | null;
	availableUntil: string | null;
	icon: VehicleIcon;
}

// Feste Auswahl; der Schlüssel ist der Name bei Phosphor („ph-van“)
export const VEHICLE_ICONS = {
	car: 'Auto',
	van: 'Van',
	bus: 'Bus',
	truck: 'Transporter',
	taxi: 'Taxi',
	bicycle: 'Fahrrad',
	train: 'Bahn'
} as const;
export type VehicleIcon = keyof typeof VEHICLE_ICONS;
// Dasselbe für Slack, das die Symbole von Phosphor nicht kennt; ohne Fahrzeug der Van
const VEHICLE_EMOJI: Record<VehicleIcon, string> = {
	car: '🚗',
	van: '🚐',
	bus: '🚌',
	truck: '🚚',
	taxi: '🚕',
	bicycle: '🚲',
	train: '🚆'
};
export const vehicleEmoji = (v?: { icon?: VehicleIcon } | null) => VEHICLE_EMOJI[v?.icon ?? 'van'];

export const seatsLabel = (n: number) => count(n, 'Platz', 'Plätze');
export const vehicleLabel = (v: Pick<Vehicle, 'name' | 'plate'>) =>
	v.plate ? `${v.name} (${v.plate})` : v.name;

export interface ScheduleDay {
	id: number;
	eventId: number;
	label: string;
	// ISO-Datum (YYYY-MM-DD) oder null, wenn der Tag (noch) keinem Kalendertag zugeordnet ist.
	date: string | null;
	sortOrder: number;
	// Planungsmodus: in „Mein Plan“ ausgeblendet
	planning: boolean;
}

// Reichweite von Gruppen und Orten: nur diese Veranstaltung, alle des Jahrgangs
// (z. B. VBT und Konferenz) oder - nur Orte - alle Jahrgänge des Projekts.
export type Scope = 'event' | 'year' | 'project';
export const SCOPES: { id: Scope; label: string }[] = [
	{ id: 'event', label: 'Nur diese Veranstaltung' },
	{ id: 'year', label: 'Ganzer Jahrgang' },
	{ id: 'project', label: 'Alle Jahrgänge des Projekts' }
];

export interface Location {
	id: number;
	eventId: number;
	name: string;
	scope: Scope;
	lat: number | null;
	lng: number | null;
	// Postanschrift (aus der Adresssuche), sonst geerbt wie die Koordinaten
	address: string | null;
	// Übergeordneter Ort (Landtag › Plenarsaal), siehe #lib/locations
	parentId: number | null;
}

export interface ScheduleItem {
	id: number;
	dayId: number;
	// "HH:MM" oder null (ohne Uhrzeit)
	time: string | null;
	endTime: string | null;
	// Freitext statt/neben der Uhrzeit, z. B. "danach", "open end"
	timeNote: string | null;
	title: string;
	locationId: number | null;
	// Koordinaten ggf. vom Eltern-Ort geerbt
	location: Location | null;
	// Gesetzt = Shuttle von hier nach locationId (siehe #lib/shuttles)
	fromLocationId: number | null;
	// Was die Slack-Nachricht zu diesem Shuttle nennt (siehe SHUTTLE_DETAILS)
	shuttleDetail: 'line' | 'driver' | 'roles' | 'all';
	// Nur bei Shuttles
	vehicleId: number | null;
	// Teilfahrten einer aufgeteilten Fahrt teilen diese Nummer
	splitId: number | null;
	vehicle: Vehicle | null;
	// Voller Pfad "Landtag › Plenarsaal" bzw. bei Shuttles "Hotel → Landtag", für Anzeige und Slack
	locationLabel: string | null;
	teamInfo: boolean;
	// Nur in „Mein Plan“ und nur bei Team-Info: wer außer einem selbst eingeteilt ist
	team?: string[];
	// Nur in „Mein Plan“ und nur bei Shuttles: Namen der Fahrer*innen
	drivers?: string[];
	// Nur in „Mein Plan“: Namen der Verantwortlichen, auch der eigene
	responsible?: string[];
	// Hinweis (nur zur Info) statt Termin; Shuttles sind immer Termine
	info: boolean;
	// Aufgabe (Spülen, Kochen …): ein Termin, der je Person gezählt wird (#lib/chores)
	chore: boolean;
	// Mindestbesetzung (nur Termine und Aufgaben), null = egal
	needed: number | null;
	sortOrder: number;
	personIds: number[];
	// Teilmenge von personIds: fahren das Shuttle
	driverIds: number[];
	// Teilmenge von personIds, nur bei Terminen/Hinweisen: verantwortlich
	responsibleIds: number[];
	// Shuttle-Status; missedIds: „nicht mitgefahren“
	departedAt: Date | null;
	arrivedAt: Date | null;
	// Gemeldete Verspätung in Minuten, 0 = pünktlich
	delayMinutes: number;
	missedIds: number[];
	// nachträglich über „Person hinzufügen“ dazugekommen
	addedIds: number[];
}

// Uhrzeit-Spalte für Anzeige und Slack-Nachricht: "09:00–10:30", "danach", "09:00 (danach)".
export function timeLabel(item: Pick<ScheduleItem, 'time' | 'endTime' | 'timeNote'>): string {
	const range = item.time ? (item.endTime ? `${item.time}–${item.endTime}` : item.time) : '';
	if (!item.timeNote) return range;
	return range ? `${range} (${item.timeNote})` : item.timeNote;
}

export interface Group {
	id: number;
	eventId: number;
	name: string;
	scope: Scope;
	personIds: number[];
}

// Ansichten der Seite; jede hat ihren eigenen Pfad (/ablauf, /personen, ...), siehe src/params/view.ts.
export const VIEW_IDS = [
	'plan',
	'meine-getraenke',
	'ablauf',
	'lage',
	'personen',
	'gruppen',
	'orte',
	'versand',
	'getraenke',
	'daten',
	'rollen',
	'ki-zugang'
] as const;
export type View = (typeof VIEW_IDS)[number];
