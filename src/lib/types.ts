export type Workspace = 'MUNBW' | 'MUNBB' | 'MUN-SH' | 'DMUN';

export const WORKSPACES: Workspace[] = ['MUNBW', 'MUNBB', 'MUN-SH', 'DMUN'];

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
}

export type MatchQuality = 'good' | 'weak' | 'poor';

export interface MessageEntry {
	personName: string;
	nameSlack: string | null;
	matchScore: number;
	matchQuality: MatchQuality;
	nItems: number;
	include: boolean;
	messageHead: string;
	messageBody: string;
}

// Marke bestimmt Akzentfarbe, Logo und den passenden Slack-Workspace.
export type Brand = 'dmun' | 'munsh' | 'munbw';
export const BRANDS: { id: Brand; label: string; workspace: Workspace }[] = [
	{ id: 'dmun', label: 'DMUN', workspace: 'DMUN' },
	{ id: 'munsh', label: 'MUN-SH', workspace: 'MUN-SH' },
	{ id: 'munbw', label: 'MUNBW', workspace: 'MUNBW' }
];

// Art der Veranstaltung innerhalb eines Jahrgangs.
export type EventKind = 'konferenz' | 'vbt' | 'epl';
export const EVENT_KINDS: { id: EventKind; label: string; long: string }[] = [
	{ id: 'konferenz', label: 'Konferenz', long: 'Konferenz' },
	{ id: 'vbt', label: 'VBT', long: 'Vorbereitungswochenende' },
	{ id: 'epl', label: 'EPL-WE', long: 'EPL-Wochenende' }
];

// Eine "Konferenz" in der DB ist eine Veranstaltung: z.B. MUN-SH 2027 Konferenz,
// MUN-SH 2027 VBT. Marke, Art und Jahrgang sind optional (alte Datensaetze).
export interface Conference {
	id: number;
	name: string;
	brand: Brand | null;
	kind: EventKind | null;
	year: number | null;
}

// Pool = Marke + Jahrgang (z.B. "munbw-2027"): teilen sich Personen und Rollen-Zuweisungen.
// Muss zu POOL_EXPR in lib/server/db.ts passen.
export function poolOf(c: Conference): string {
	return c.brand && c.year ? `${c.brand}-${c.year}` : `c${c.id}`;
}
export function poolLabel(c: Conference): string {
	return c.brand && c.year ? `${BRANDS.find((b) => b.id === c.brand)?.label} ${c.year}` : c.name;
}

export interface Person {
	id: number;
	conferenceId: number;
	name: string;
	// Einziger Schluessel fuers Login: nur wer hier genau seine Login-E-Mail
	// hinterlegt hat, sieht diesen Zeitplan - siehe findPeopleForEmail().
	email: string | null;
}

export interface ScheduleDay {
	id: number;
	conferenceId: number;
	label: string;
	// ISO-Datum (YYYY-MM-DD) oder null, wenn der Tag (noch) keinem Kalendertag zugeordnet ist.
	date: string | null;
	sortOrder: number;
}

// Reichweite von Gruppen und Orten: nur diese Veranstaltung, alle des Jahrgangs
// (Marke + Jahr, z.B. VBT und Konferenz) oder - nur Orte - alle Jahrgänge der Marke.
export type Scope = 'event' | 'year' | 'conference';
export const SCOPES: { id: Scope; label: string }[] = [
	{ id: 'event', label: 'Nur diese Veranstaltung' },
	{ id: 'year', label: 'Ganzer Jahrgang' },
	{ id: 'conference', label: 'Alle Jahrgänge der Konferenz' }
];

export interface Location {
	id: number;
	conferenceId: number;
	name: string;
	scope: Scope;
	lat: number | null;
	lng: number | null;
}

export interface ScheduleItem {
	id: number;
	dayId: number;
	time: string;
	endTime: string | null;
	title: string;
	locationId: number | null;
	location: Location | null;
	teamInfo: boolean;
	sortOrder: number;
	personIds: number[];
}

export interface Group {
	id: number;
	conferenceId: number;
	name: string;
	scope: Scope;
	personIds: number[];
}

// Ansichten der Seite; jede hat ihren eigenen Pfad (/ablauf, /personen, ...), siehe src/params/view.ts.
export const VIEW_IDS = ['plan', 'ablauf', 'personen', 'gruppen', 'orte', 'versand', 'daten', 'rollen'] as const;
export type View = (typeof VIEW_IDS)[number];
