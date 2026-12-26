// Berechtigungen und Rollen - geteilt von Server (Prüfung) und Client (Navigation, Rollen-Editor),
// daher ohne Server-Imports. Eine Rolle ist nur ein Bündel dieser Strings; zugewiesen wird sie
// per E-Mail entweder für alle Veranstaltungen oder für einen Jahrgang (alle seine Veranstaltungen).

export const PERMISSION_GROUPS = [
	{
		label: 'Veranstaltungen',
		permissions: [{ id: 'events.manage', label: 'anlegen, bearbeiten, löschen' }]
	},
	{
		label: 'Ablaufplan',
		permissions: [
			{ id: 'schedule.read', label: 'ansehen' },
			{ id: 'schedule.edit', label: 'bearbeiten' }
		]
	},
	{
		label: 'Personen',
		permissions: [
			{ id: 'people.read', label: 'ansehen' },
			{ id: 'people.edit', label: 'bearbeiten' },
			// Bewusst nicht in „bearbeiten“ enthalten: der Plan so, wie die Person selbst ihn sieht
			{ id: 'people.plan', label: '„Mein Plan“ anderer ansehen' }
		]
	},
	{
		label: 'Gruppen',
		permissions: [
			{ id: 'groups.read', label: 'ansehen' },
			{ id: 'groups.edit', label: 'bearbeiten' }
		]
	},
	{
		label: 'Orte',
		permissions: [
			{ id: 'locations.read', label: 'ansehen' },
			{ id: 'locations.edit', label: 'bearbeiten' }
		]
	},
	{
		label: 'Daten',
		permissions: [
			{ id: 'data.import', label: 'importieren' },
			{ id: 'data.export', label: 'exportieren' }
		]
	},
	{
		label: 'Slack',
		permissions: [
			{ id: 'slack.send_test', label: 'an Test-Channel senden' },
			{ id: 'slack.send_live', label: 'echt versenden' }
		]
	},
	{
		label: 'Shuttles',
		permissions: [
			{ id: 'shuttles.read', label: 'Lagebild und Warnungen ansehen' },
			{
				id: 'shuttles.edit',
				label: 'Startorte setzen, alle Shuttles abhaken, Warnungen stummschalten'
			}
		]
	},
	{
		label: 'Getränkeliste',
		permissions: [{ id: 'drinks.manage', label: 'Sorten, Preise und Abrechnung verwalten' }]
	},
	{
		label: 'Rollen',
		permissions: [{ id: 'roles.manage', label: 'Rollen und Zuweisungen verwalten' }]
	},
	{
		// Schaltet nur den Zugang frei; was der Assistent sieht und ändert, regeln die übrigen Rechte.
		label: 'KI-Assistent',
		permissions: [
			{ id: 'ai.use', label: 'nutzen' },
			{ id: 'ai.log', label: 'Protokoll ansehen' }
		]
	}
] as const;

export type Permission = (typeof PERMISSION_GROUPS)[number]['permissions'][number]['id'];
export const PERMISSIONS: Permission[] = PERMISSION_GROUPS.flatMap((g) =>
	g.permissions.map((p) => p.id)
);

// Wer bearbeiten darf, darf auch ansehen; wer echt versendet, darf auch testen.
// So kann eine Rolle nicht in sich widersprüchlich sein.
export const IMPLIED_BY: Partial<Record<Permission, Permission>> = {
	'schedule.read': 'schedule.edit',
	'people.read': 'people.edit',
	'groups.read': 'groups.edit',
	'locations.read': 'locations.edit',
	'shuttles.read': 'shuttles.edit',
	'slack.send_test': 'slack.send_live'
};

export interface Access {
	// Steht in ADMIN_EMAILS: hat immer alles, lässt sich nicht per UI entziehen.
	globalAdmin: boolean;
	// Aus Rollen, die für alle Veranstaltungen zugewiesen sind.
	global: Permission[];
	// Aus Rollen für einen Jahrgang, aufgefächert auf seine Veranstaltungen (nach event id).
	byEvent: Record<number, Permission[]>;
	// Nur bei KI-Assistenten (narrowAccess): gilt ausschließlich in diesen Veranstaltungen, auch für
	// Rechte ohne Rolle (eingeteilt im Shuttle).
	onlyEvents?: number[];
}

export const NO_ACCESS: Access = { globalAdmin: false, global: [], byEvent: {} };

function has(list: Permission[] | undefined, perm: Permission): boolean {
	if (!list) return false;
	const implied = IMPLIED_BY[perm];
	return list.includes(perm) || (!!implied && list.includes(implied));
}

// Ohne eventId zählt nur, was für alle Veranstaltungen gilt (z. B. Veranstaltung anlegen).
export function can(access: Access, perm: Permission, eventId?: number | null): boolean {
	if (access.globalAdmin || has(access.global, perm)) return true;
	return eventId != null && has(access.byEvent[eventId], perm);
}

// Für Dinge ohne Veranstaltungsbezug (Slack-Status, Geocoding, Datei einlesen):
// reicht die Berechtigung für irgendeine Veranstaltung.
export function canSomewhere(access: Access, perm: Permission): boolean {
	return can(access, perm) || Object.values(access.byEvent).some((list) => has(list, perm));
}

// Gehört zum Orga-Team, sieht also mehr als „Mein Plan“.
export function isStaff(access: Access): boolean {
	return access.globalAdmin || access.global.length > 0 || Object.keys(access.byEvent).length > 0;
}

export function canSeeEvent(access: Access, eventId: number): boolean {
	return (
		access.globalAdmin || access.global.length > 0 || (access.byEvent[eventId]?.length ?? 0) > 0
	);
}

export interface Role {
	id: number;
	name: string;
	permissions: Permission[];
}

export interface RoleAssignment {
	id: number;
	email: string;
	roleId: number;
	// Jahrgang, null = für alle Veranstaltungen
	editionId: number | null;
}

// Für den KI-Assistenten: dieselben Rechte, aber nur in diesen Veranstaltungen (einem Jahrgang).
// Globale Rechte und Global Admin werden auf genau diese Veranstaltungen heruntergebrochen, damit
// Regeln und Guards nichts außerhalb erreichen.
export function narrowAccess(access: Access, eventIds: number[]): Access {
	const byEvent: Record<number, Permission[]> = {};
	for (const id of eventIds) {
		const perms = access.globalAdmin
			? PERMISSIONS
			: [...new Set([...access.global, ...(access.byEvent[id] ?? [])])];
		if (perms.length) byEvent[id] = perms;
	}
	return { globalAdmin: false, global: [], byEvent, onlyEvents: eventIds };
}

// Als andere Person angemeldet: ihre Rechte ohne alles, was nach außen geht oder Rechte vergibt.
const NOT_IMPERSONATED: Permission[] = ['slack.send_live', 'roles.manage', 'ai.use', 'ai.log'];
export function impersonatedAccess(access: Access): Access {
	const keep = (list: Permission[]) => {
		const rest = list.filter((p) => !NOT_IMPERSONATED.includes(p));
		// steckte in „echt versenden“
		if (list.includes('slack.send_live') && !rest.includes('slack.send_test'))
			rest.push('slack.send_test');
		return rest;
	};
	return {
		...access,
		globalAdmin: false,
		global: keep(access.global),
		byEvent: Object.fromEntries(Object.entries(access.byEvent).map(([id, l]) => [id, keep(l)]))
	};
}

// Meldung des Servers bei fehlendem Recht; „Mein Plan“ anderer erkennt sie wieder
export const DENIED = 'Dafür fehlt dir die Berechtigung.';
