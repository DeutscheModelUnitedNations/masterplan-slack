// KI-Zugang: eigene Verbindungen (Assistenten, die man verbunden hat) und das Protokoll der Aufrufe.
// Das eigene Protokoll sieht, wer ai.use oder ai.log hat; das aller nur mit ai.log.
import { and, desc, eq } from 'drizzle-orm';
import { error } from '@sveltejs/kit';
import { can } from '#lib/permissions.ts';
import { db, schema } from '#api/db/db.ts';
import { schemaBuilder } from '#api/rumble.ts';
import { getEvent } from '#api/services/events.ts';
import { requirePermission } from '#api/services/guard.ts';

const { mcpCalls, mcpConnections } = schema;
const LOG_LIMIT = 300;

schemaBuilder.queryFields((t) => ({
	// JSON: { id, client, createdAt, lastUsedAt, blocked }[] - nur die eigenen; blocked = getrennt.
	aiConnections: t.field({
		type: 'JSON',
		resolve: async (_root, _args, ctx) => {
			if (!ctx.email || ctx.impersonated) return [];
			return db
				.select({
					id: mcpConnections.id,
					client: mcpConnections.name,
					createdAt: mcpConnections.createdAt,
					lastUsedAt: mcpConnections.lastUsedAt,
					blocked: mcpConnections.blocked
				})
				.from(mcpConnections)
				.where(eq(mcpConnections.email, ctx.email))
				.orderBy(mcpConnections.blocked, desc(mcpConnections.lastUsedAt));
		}
	}),
	// JSON: die neuesten Aufrufe im Jahrgang der Veranstaltung; all = von allen (nur mit ai.log, dann mit E-Mail).
	aiCalls: t.field({
		type: 'JSON',
		args: { eventId: t.arg.int({ required: true }), all: t.arg.boolean() },
		resolve: async (_root, { eventId, all }, ctx) => {
			if (all) requirePermission(ctx.access, 'ai.log', eventId);
			else if (!can(ctx.access, 'ai.use', eventId) && !can(ctx.access, 'ai.log', eventId))
				error(403, 'Dafür fehlt dir die Berechtigung.');
			const { editionId } = await getEvent(eventId);
			const rows = await db
				.select({
					id: mcpCalls.id,
					at: mcpCalls.at,
					email: mcpCalls.email,
					client: mcpCalls.client,
					tool: mcpCalls.tool,
					arguments: mcpCalls.arguments,
					outcome: mcpCalls.outcome,
					message: mcpCalls.message,
					eventId: mcpCalls.eventId
				})
				.from(mcpCalls)
				.where(
					and(
						eq(mcpCalls.editionId, editionId),
						all ? undefined : eq(mcpCalls.email, ctx.email ?? '')
					)
				)
				.orderBy(desc(mcpCalls.at))
				.limit(LOG_LIMIT);
			return all ? rows : rows.map(({ email: _, ...r }) => r);
		}
	})
}));

schemaBuilder.mutationFields((t) => ({
	// Trennt eine eigene Verbindung (blocked) oder lässt sie wieder zu. Wirkt ab dem nächsten Aufruf.
	setAiConnectionBlocked: t.field({
		type: 'Boolean',
		args: { id: t.arg.int({ required: true }), blocked: t.arg.boolean({ required: true }) },
		resolve: async (_root, { id, blocked }, ctx) => {
			if (ctx.impersonated) error(403, 'Den KI-Zugang regelt nur die Person selbst.');
			const found = await db
				.update(mcpConnections)
				.set({ blocked })
				.where(and(eq(mcpConnections.id, id), eq(mcpConnections.email, ctx.email ?? '')))
				.returning({ id: mcpConnections.id });
			if (!found.length) error(404, 'Diese Verbindung gibt es nicht.');
			return true;
		}
	})
}));
