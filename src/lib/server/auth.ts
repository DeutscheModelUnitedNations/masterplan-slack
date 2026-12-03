import { error } from '@sveltejs/kit';
import { env } from '$env/dynamic/private';
import { can, canSomewhere, type Permission } from '$lib/permissions';
import { conferenceIdsOf, type OwnedKind } from './schedule';

// Die Auth-Middleware "dmun-team-auth" ist traefik-forward-auth
// (github.com/thomseddon/traefik-forward-auth) mit Google als Provider. Sie
// loggt Nutzer per Google ein und reicht die E-Mail im X-Forwarded-User-Header
// durch - dafuer muss die Traefik-Middleware "authResponseHeaders=X-Forwarded-User"
// gesetzt haben, sonst kommt der Header hier nie an.
export function emailFromRequest(request: Request): string | null {
	const headerName = env.AUTH_EMAIL_HEADER || 'X-Forwarded-User';
	const email = request.headers.get(headerName);
	return email?.trim().toLowerCase() || null;
}

// Global Admins stehen in ADMIN_EMAILS und haben immer alle Berechtigungen.
export function globalAdminEmails(): string[] {
	return (env.ADMIN_EMAILS ?? '')
		.split(',')
		.map((e) => e.trim().toLowerCase())
		.filter(Boolean);
}

export function isGlobalAdmin(email: string | null): boolean {
	return !!email && globalAdminEmails().includes(email);
}

const DENIED = 'Dafür fehlt dir die Berechtigung.';

// conferenceId weggelassen/null: nur eine Berechtigung für alle Veranstaltungen zählt.
export function requirePermission(locals: App.Locals, perm: Permission, conferenceId?: number | null): void {
	if (!can(locals.access, perm, conferenceId)) error(403, DENIED);
}

// Eine der Berechtigungen reicht (z.B. Personenliste für den Ablaufplan-Editor).
export function requireOneOf(locals: App.Locals, perms: Permission[], conferenceId: number): void {
	if (!perms.some((p) => can(locals.access, p, conferenceId))) error(403, DENIED);
}

export function requireSomewhere(locals: App.Locals, perm: Permission): void {
	if (!canSomewhere(locals.access, perm)) error(403, DENIED);
}

// Für Routen mit Datensatz-ID: Konferenz nachschlagen, prüfen, Konferenz-ID zurückgeben.
export async function requireOn(locals: App.Locals, perm: Permission, kind: OwnedKind, id: number): Promise<number> {
	// Personen gehören zu mehreren Veranstaltungen (ihrem Pool) - eine davon mit Recht reicht.
	const conferenceId = (await conferenceIdsOf(kind, id)).find((c) => can(locals.access, perm, c));
	if (conferenceId == null) error(403, DENIED);
	return conferenceId;
}

// Verweise im Request-Body (Person, Tag, Ort) müssen in derselben Konferenz liegen -
// sonst könnte man mit Rechten für A Daten von B verknüpfen.
export async function requireSameConference(kind: OwnedKind, id: number, conferenceId: number): Promise<void> {
	if (!(await conferenceIdsOf(kind, id)).includes(conferenceId)) error(400, 'Gehört zu einer anderen Veranstaltung.');
}

export function conferenceIdParam(value: unknown): number {
	const id = Number(value);
	if (!Number.isInteger(id) || id <= 0) error(400, 'conferenceId fehlt.');
	return id;
}
