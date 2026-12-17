// „Mein Plan“ und der Import eines Masterplans.
import type { ImportPayload } from '$lib/import';
import { schemaBuilder } from '$api/rumble';
import { requirePermission } from '$api/services/guard';
import { findPeopleForEmail } from '$api/services/people';
import { getPersonalSchedule } from '$api/services/schedule';
import { importIntoEvent } from '$api/services/spreadsheet';

schemaBuilder.queryFields((t) => ({
	// Bewusst ohne Regel: jede:r Eingeloggte sieht die eigenen Zeitpläne, aber wirklich nur die
	// eigenen - aus allen Veranstaltungen, in deren Jahrgang eine Person mit genau der Login-E-Mail
	// steht (findPeopleForEmail, kein Raten). eventId wählt eine davon, alles andere wird ignoriert.
	// JSON in der Form { match, events, days } (siehe PersonalScheduleDay).
	mySchedule: t.field({
		type: 'JSON',
		args: { eventId: t.arg.int() },
		resolve: async (_root, { eventId }, ctx) => {
			const empty = { match: null, events: [], days: [] };
			if (!ctx.email) return empty;
			const entries = await findPeopleForEmail(ctx.email);
			if (entries.length === 0) return empty;
			const entry = entries.find((e) => e.event.id === eventId) ?? entries[0];
			return {
				match: { name: entry.person.name, personId: entry.person.id, eventId: entry.event.id, presences: entry.person.presences },
				events: entries.map((e) => e.event),
				days: await getPersonalSchedule(entry.person.id, entry.event.id)
			};
		}
	})
}));

schemaBuilder.mutationFields((t) => ({
	// payload: das im Browser zugeordnete ImportPayload (src/lib/import.ts). Liefert die Zusammenfassung.
	importMasterplan: t.field({
		type: 'JSON',
		args: { eventId: t.arg.int({ required: true }), payload: t.arg({ type: 'JSON', required: true }) },
		resolve: async (_root, { eventId, payload }, ctx) => {
			requirePermission(ctx.access, 'data.import', eventId);
			return importIntoEvent(eventId, payload as ImportPayload);
		}
	})
}));
