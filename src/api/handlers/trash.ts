// Papierkorb und Verlauf (services/trash.ts). Wer etwas sieht, hängt am Recht für die Art: Verlauf mit
// …read, Papierkorb und Wiederherstellen mit …edit - in der Veranstaltung, der es gehört(e).
import { error } from '@sveltejs/kit';
import { eq } from 'drizzle-orm';
import { can } from '#lib/permissions.ts';
import { db, schema } from '#api/db/db.ts';
import type { TrashKind } from '#api/db/schema.ts';
import { mcpTool } from '#api/mcp/mcpTool.ts';
import { schemaBuilder } from '#api/rumble.ts';
import { getEvent } from '#api/services/events.ts';
import { requireOn } from '#api/services/guard.ts';
import {
	getTrash,
	listHistory,
	listTrash,
	READ_PERMISSION,
	restore,
	revertItem,
	TRASH_PERMISSION
} from '#api/services/trash.ts';

const KINDS: TrashKind[] = ['item', 'person', 'location', 'group'];
const kindParam = (v: string): TrashKind =>
	(KINDS as string[]).includes(v) ? (v as TrashKind) : error(400, 'Unbekannte Art.');

// Wer geändert hat: der Name, wenn die E-Mail zu einer Person des Jahrgangs gehört, sonst die E-Mail.
async function namesOf(editionId: number) {
	const rows = await db
		.select({ name: schema.people.name, email: schema.people.email })
		.from(schema.people)
		.where(eq(schema.people.editionId, editionId));
	// „x@… als y@…“: als andere Person angemeldet (context.ts, `by`)
	return (by: string | null) =>
		by
			?.split(' als ')
			.map((email) => rows.find((r) => r.email === email)?.name ?? email)
			.join(' als ') ?? null;
}

schemaBuilder.queryFields((t) => ({
	// JSON: { id, text, by, at }[] - neueste zuerst
	history: t.field({
		type: 'JSON',
		args: { kind: t.arg.string({ required: true }), id: t.arg.int({ required: true }) },
		resolve: async (_root, args, ctx) => {
			const kind = kindParam(args.kind);
			const eventId = await requireOn(ctx.access, READ_PERMISSION[kind], kind, args.id);
			const name = await namesOf((await getEvent(eventId)).editionId);
			return (await listHistory(kind, args.id)).map((h) => ({ ...h, by: name(h.by) }));
		}
	}),
	// JSON: { id, kind, label, deletedBy, deletedAt }[] - was im Jahrgang der Veranstaltung gelöscht
	// wurde und hier wiederhergestellt werden darf.
	trash: t.field({
		type: 'JSON',
		args: { eventId: t.arg.int({ required: true }) },
		resolve: async (_root, { eventId }, ctx) => {
			const { editionId } = await getEvent(eventId);
			const name = await namesOf(editionId);
			return (await listTrash(editionId))
				.filter((r) => can(ctx.access, TRASH_PERMISSION[r.kind], r.eventId ?? eventId))
				.map(({ eventId: _e, ...r }) => ({ ...r, deletedBy: name(r.deletedBy) }));
		}
	})
}));

schemaBuilder.mutationFields((t) => ({
	// Programmpunkt auf den Stand vor einer Verlaufs-Änderung zurücksetzen (services/trash.ts)
	revertHistory: t.field({
		type: 'Int',
		args: { id: t.arg.int({ required: true }) },
		resolve: async (_root, { id }, ctx) => {
			const [entry] = await db
				.select({ kind: schema.history.kind, entityId: schema.history.entityId })
				.from(schema.history)
				.where(eq(schema.history.id, id));
			if (entry?.kind !== 'item') error(400, 'Zu dieser Änderung ist kein Stand gespeichert.');
			await requireOn(ctx.access, 'schedule.edit', 'item', entry.entityId);
			return revertItem(id, ctx.by);
		}
	}),
	restoreFromTrash: t.field({
		extensions: mcpTool({
			riders: (a) => ({ trash: a.id }),
			description:
				'Restores something deleted in the last 30 days (a schedule item, person, place or group) with its links; ids from the trash query.'
		}),
		type: 'Boolean',
		args: { id: t.arg.int({ required: true }), eventId: t.arg.int({ required: true }) },
		resolve: async (_root, { id, eventId }, ctx) => {
			const row = await getTrash(id);
			// Personen gehören zum Jahrgang: dann zählt die Veranstaltung der Anfrage, im selben Jahrgang.
			if (row.eventId == null && (await getEvent(eventId)).editionId !== row.editionId)
				error(403, 'Keine Berechtigung.');
			if (!can(ctx.access, TRASH_PERMISSION[row.kind], row.eventId ?? eventId))
				error(403, 'Keine Berechtigung.');
			await restore(id, ctx.by);
			return true;
		}
	})
}));
