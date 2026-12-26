import type { RequestEvent } from '@sveltejs/kit';
import { eq } from 'drizzle-orm';
import { PERMISSIONS, can, type Permission } from '#lib/permissions.ts';
import type { Project } from '#lib/types.ts';
import { db, schema } from './db/db';

const { editions, events } = schema;

// Wo eine Berechtigung gilt: überall, oder in diesen Veranstaltungen (und deren Jahrgängen/Projekten).
export type Reach = 'all' | { events: number[]; editions: number[]; projects: Project[] };

// rumble-Regeln laufen synchron gegen den Kontext, deshalb steht hier einmal pro Anfrage fertig
// berechnet, wo jede Berechtigung gilt. Die Veranstaltungstabelle bleibt klein.
export async function context(event: RequestEvent) {
	const { access, email, impersonator } = event.locals;
	// Wer etwas geändert hat, für Verlauf und Fahrten: nennt auch, wer als die Person angemeldet war
	const by = impersonator ? `${impersonator} als ${email}` : email;
	const rows = await db
		.select({ id: events.id, editionId: events.editionId, project: editions.project })
		.from(events)
		.innerJoin(editions, eq(editions.id, events.editionId));

	const reaches = new Map<Permission, Reach>(
		PERMISSIONS.map((perm) => {
			if (can(access, perm)) return [perm, 'all'];
			const mine = rows.filter((r) => can(access, perm, r.id));
			return [
				perm,
				{
					events: mine.map((r) => r.id),
					editions: [...new Set(mine.map((r) => r.editionId))],
					projects: [...new Set(mine.map((r) => r.project))]
				}
			];
		})
	);
	return {
		email,
		by,
		impersonated: !!impersonator,
		access,
		reach: (perm: Permission) => reaches.get(perm)!
	};
}
