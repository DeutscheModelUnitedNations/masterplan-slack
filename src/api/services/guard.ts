import { error } from '@sveltejs/kit';
import { can, canSomewhere, type Access, type Permission } from '$lib/permissions';
import { eventIdsOf, type OwnedKind } from './ownership';

const DENIED = 'Dafür fehlt dir die Berechtigung.';

// eventId weggelassen/null: nur eine Berechtigung für alle Veranstaltungen zählt.
export function requirePermission(access: Access, perm: Permission, eventId?: number | null): void {
	if (!can(access, perm, eventId)) error(403, DENIED);
}

// Eine der Berechtigungen reicht (z.B. Personenliste für den Ablaufplan-Editor).
export function requireOneOf(access: Access, perms: Permission[], eventId: number): void {
	if (!perms.some((p) => can(access, p, eventId))) error(403, DENIED);
}

export function requireSomewhere(access: Access, perm: Permission): void {
	if (!canSomewhere(access, perm)) error(403, DENIED);
}

// Für Datensätze mit ID: Veranstaltung nachschlagen, prüfen, eine Veranstaltung mit Recht zurückgeben.
// Personen/Orte/Gruppen gehören zu mehreren Veranstaltungen - eine davon mit Recht reicht.
export async function requireOn(access: Access, perm: Permission, kind: OwnedKind, id: number): Promise<number> {
	const eventId = (await eventIdsOf(kind, id)).find((e) => can(access, perm, e));
	if (eventId == null) error(403, DENIED);
	return eventId;
}

// Verweise (Person, Tag, Ort) müssen zur selben Veranstaltung gehören - sonst könnte man mit
// Rechten für A Daten von B verknüpfen.
export async function requireSameEvent(kind: OwnedKind, id: number, eventId: number): Promise<void> {
	if (!(await eventIdsOf(kind, id)).includes(eventId)) error(400, 'Gehört zu einer anderen Veranstaltung.');
}

export function idParam(value: unknown, name = 'id'): number {
	const id = Number(value);
	if (!Number.isInteger(id) || id <= 0) error(400, `${name} fehlt.`);
	return id;
}
