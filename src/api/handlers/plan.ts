// „Mein Plan“ und der Import eines Masterplans.
import { error } from '@sveltejs/kit';
import type { ImportPayload } from '#lib/import.ts';
import { can } from '#lib/permissions.ts';
import { schemaBuilder, type ApiContext } from '#api/rumble.ts';
import { requirePermission } from '#api/services/guard.ts';
import { currentEvent, listEvents } from '#api/services/events.ts';
import { calendarStatus, createCalendarLink, deleteCalendarLink } from '#api/services/calendar.ts';
import { findPeopleForEmail, listPeople } from '#api/services/people.ts';
import { getPersonalSchedule } from '#api/services/schedule.ts';
import { berlinNow, cancellingTrips } from '#api/services/shuttleBot.ts';
import { importIntoEvent } from '#api/services/spreadsheet.ts';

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
			// Ohne (gültige) Wahl die laufende oder nächste, nicht einfach die neueste: Hier entscheidet sich
			// auch, auf wessen Getränkeliste ein Strich landet.
			const wanted = entries.some((e) => e.event.id === eventId)
				? eventId
				: await currentEvent(
						entries.map((e) => e.event.id),
						berlinNow().date
					);
			const entry = entries.find((e) => e.event.id === wanted) ?? entries[0];
			return {
				match: {
					name: entry.person.name,
					personId: entry.person.id,
					eventId: entry.event.id,
					presences: entry.person.presences
				},
				events: entries.map((e) => e.event),
				days: await getPersonalSchedule(entry.person.id, entry.event.id),
				// Kalender-Abo: seit wann, gültig bis (das Token selbst steht nirgends)
				calendar: await calendarStatus(entry.person.id, entry.event.editionId)
			};
		}
	}),
	// „Mein Plan“ einer anderen Person, nur zum Lesen: gleiche Form wie mySchedule, aber ohne Anwesenheit
	// und Kalender-Abo. Zum Abhaken von Fahrten prüfen die Mutationen selbst, wer fragt.
	personSchedule: t.field({
		type: 'JSON',
		args: { personId: t.arg.int({ required: true }), eventId: t.arg.int({ required: true }) },
		resolve: async (_root, { personId, eventId }, ctx) => {
			requirePermission(ctx.access, 'people.plan', eventId);
			const person = (await listPeople(eventId)).find((p) => p.id === personId);
			if (!person) error(404, 'Diese Person gibt es in der Veranstaltung nicht.');
			const all = await listEvents();
			const { editionId } = all.find((e) => e.id === eventId)!;
			return {
				match: { name: person.name, personId, eventId, presences: [] },
				events: all.filter(
					(e) => e.editionId === editionId && can(ctx.access, 'people.plan', e.id)
				),
				days: await getPersonalSchedule(personId, eventId),
				calendar: null
			};
		}
	})
}));

// Die eigene Person in der Veranstaltung (wie „Mein Plan“), sonst Fehler. Nur fürs Kalender-Abo: Der Link
// ist ein Geheimnis der Person und ein neuer macht ihren alten ungültig.
async function myPerson({ email, impersonated }: ApiContext, eventId: number) {
	if (impersonated) error(403, 'Das Kalender-Abo richtet nur die Person selbst ein.');
	const entry = email
		? (await findPeopleForEmail(email)).find((e) => e.event.id === eventId)
		: null;
	if (!entry) error(403, 'Für dich gibt es in dieser Veranstaltung keinen Plan.');
	return entry.person;
}

schemaBuilder.mutationFields((t) => ({
	// Neuer geheimer Link fürs Kalender-Abo; der alte gilt dann nicht mehr. Liefert den Pfad (/kalender/…).
	createCalendarLink: t.field({
		type: 'String',
		args: { eventId: t.arg.int({ required: true }) },
		resolve: async (_root, { eventId }, ctx) =>
			`/kalender/${await createCalendarLink(await myPerson(ctx, eventId))}.ics`
	}),
	deleteCalendarLink: t.field({
		type: 'Boolean',
		args: { eventId: t.arg.int({ required: true }) },
		resolve: async (_root, { eventId }, ctx) => (
			await deleteCalendarLink((await myPerson(ctx, eventId)).id),
			true
		)
	}),
	// payload: das im Browser zugeordnete ImportPayload (src/lib/import.ts). Liefert die Zusammenfassung.
	importMasterplan: t.field({
		type: 'JSON',
		args: {
			eventId: t.arg.int({ required: true }),
			payload: t.arg({ type: 'JSON', required: true })
		},
		resolve: async (_root, { eventId, payload }, ctx) => {
			requirePermission(ctx.access, 'data.import', eventId);
			return cancellingTrips(eventId, () => importIntoEvent(eventId, payload as ImportPayload));
		}
	})
}));
