import { inArray } from 'drizzle-orm';
import { eventLabel } from '#lib/types.ts';
import { db, schema } from '#api/db/db.ts';
import { getEvent } from '#api/services/events.ts';
import { decide, getApproval, statusOf } from '#api/mcp/approval.ts';
import type { Actions, PageServerLoad } from './$types';

// Freigabe einer Aktion, die ein KI-Assistent angestoßen hat. Die Sitzung verlangt schon
// hooks.server.ts (sonst Login mit returnTo); sehen und entscheiden darf nur, für wen sie gestellt ist.
export const load: PageServerLoad = async ({ params, locals }) => {
	const row = await getApproval(params.id, locals.email);
	const event = await getEvent(row.eventId);
	const people = row.personIds?.length
		? (
				await db
					.select({ name: schema.people.name })
					.from(schema.people)
					.where(inArray(schema.people.id, row.personIds))
			)
				.map((p) => p.name)
				.sort((a, b) => a.localeCompare(b, 'de'))
		: [];
	return {
		client: row.client,
		summary: row.summary,
		event: eventLabel(event),
		project: event.project,
		people,
		createdAt: row.createdAt,
		expiresAt: row.expiresAt,
		decidedAt: row.decidedAt,
		status: statusOf(row),
		failed: (row.result as { error?: string } | null)?.error ?? null
	};
};

export const actions: Actions = {
	approve: (event) => decide(event, event.params.id, true),
	reject: (event) => decide(event, event.params.id, false)
};
