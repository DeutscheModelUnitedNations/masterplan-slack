// KI-Zugang: eigene Verbindungen (Assistenten, die man verbunden hat) und das Protokoll der Aufrufe.
// Das eigene Protokoll sieht, wer ai.use oder ai.log hat; das aller nur mit ai.log.
import { and, desc, eq, gt } from 'drizzle-orm';
import { error } from '@sveltejs/kit';
import { can } from '#lib/permissions.ts';
import { db, schema } from '#api/db/db.ts';
import { schemaBuilder } from '#api/rumble.ts';
import { getEvent } from '#api/services/events.ts';
import { requirePermission } from '#api/services/guard.ts';

const { mcpCalls, mcpClients, mcpGrants } = schema;
const LOG_LIMIT = 300;

schemaBuilder.queryFields((t) => ({
	// JSON: { id, client, createdAt, lastUsedAt, expiresAt }[] - nur die eigenen, noch gültigen.
	aiConnections: t.field({
		type: 'JSON',
		resolve: async (_root, _args, ctx) => {
			if (!ctx.email) return [];
			return db
				.select({
					id: mcpGrants.id,
					client: mcpClients.name,
					createdAt: mcpGrants.createdAt,
					lastUsedAt: mcpGrants.lastUsedAt,
					expiresAt: mcpGrants.expiresAt
				})
				.from(mcpGrants)
				.innerJoin(mcpClients, eq(mcpClients.id, mcpGrants.clientId))
				.where(and(eq(mcpGrants.email, ctx.email), gt(mcpGrants.expiresAt, new Date())))
				.orderBy(desc(mcpGrants.lastUsedAt));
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
	// Trennt eine eigene Verbindung: das Refresh-Token ist weg, das Access-Token wirkt ab sofort nicht mehr.
	revokeAiConnection: t.field({
		type: 'Boolean',
		args: { id: t.arg.int({ required: true }) },
		resolve: async (_root, { id }, ctx) => {
			const gone = await db
				.delete(mcpGrants)
				.where(and(eq(mcpGrants.id, id), eq(mcpGrants.email, ctx.email ?? '')))
				.returning({ id: mcpGrants.id });
			if (!gone.length) error(404, 'Diese Verbindung gibt es nicht (mehr).');
			return true;
		}
	})
}));
