// Freigaben: Was ein KI-Assistent anstößt und Teammitglieder direkt erreicht, führt er nicht selbst
// aus. Er bekommt einen Link; die Person, die ihn verbunden hat, gibt es in TMK-Bot frei (/freigabe/<id>)
// - mit ihrer eigenen Sitzung. Ein Ja im Chat oder ein Skript, das Vorschau und Bestätigung in einem
// Rutsch aufruft („Code Mode“), reicht dafür nicht.
import { error, type RequestEvent } from '@sveltejs/kit';
import { and, eq, gt, isNull } from 'drizzle-orm';
import { narrowAccess, type Access } from '#lib/permissions.ts';
import { db, schema } from '#api/db/db.ts';
import { getEvent, listEvents } from '#api/services/events.ts';
import { requireOn, requirePermission, requireSameEvent } from '#api/services/guard.ts';
import { getDay } from '#api/services/schedule.ts';
import { McpRefusal, run, schemaOf } from './graphql';
import { mutationDocument, mutationTools } from './mutations';
import { describeChange } from './riders';
import { sendDayPlans, type SendInput } from './send';

const { mcpApprovals, mcpCalls } = schema;
const VALID_HOURS = 24;

/** Was freigegeben werden soll, für Menschen beschrieben - und dabei geprüft, ob es überhaupt geht. */
async function summarize(
	access: Access,
	eventId: number,
	tool: string,
	args: Record<string, unknown>
): Promise<string> {
	const dayLabel = async (id: unknown) => {
		await requireSameEvent('day', Number(id), eventId);
		return (await getDay(Number(id))).label;
	};
	switch (tool) {
		case 'send_day_plans': {
			const n = (args.personIds as number[]).length;
			return `Tagesplan „${await dayLabel(args.dayId)}“ als Slack-Direktnachricht an ${n} ${n === 1 ? 'Person' : 'Personen'}${args.onlyChanges ? ' (nur Änderungen)' : ''}`;
		}
		case 'setDayPlanning':
			await requireOn(access, 'schedule.edit', 'day', Number(args.id));
			return `Tag „${await dayLabel(args.id)}“ für alle Eingeteilten sichtbar machen (Planungsmodus aus)`;
		case 'createDay':
			requirePermission(access, 'schedule.edit', eventId);
			return `Tag „${args.label}“ anlegen, gleich für alle Eingeteilten sichtbar (ohne Planungsmodus)`;
		case 'setShuttleSlack':
			requirePermission(access, 'shuttles.edit', eventId);
			requirePermission(access, 'slack.send_live', eventId);
			return `Nachrichten zu Fahrten an alle Eingeteilten einschalten (${args.leadMinutes} Minuten vor Abfahrt)`;
		default:
			return describeChange(tool, args);
	}
}

/** Legt die Anfrage an und sagt dem Assistenten, dass noch nichts passiert ist. */
export async function requestApproval(
	event: RequestEvent,
	request: { eventId: number; tool: string; args: Record<string, unknown>; client: string }
) {
	const { eventId, tool, args, client } = request;
	const summary = await summarize(event.locals.access, eventId, tool, args);
	const [row] = await db
		.insert(mcpApprovals)
		.values({
			eventId,
			email: event.locals.email!,
			client,
			tool,
			arguments: args,
			summary,
			personIds: (args.personIds as number[] | undefined) ?? null,
			expiresAt: new Date(Date.now() + VALID_HOURS * 3600_000)
		})
		.returning();
	return {
		pending: true,
		approvalId: row.id,
		approvalUrl: `${event.url.origin}/freigabe/${row.id}`,
		// Die Seite zeigt der Person echte Namen, der Assistent bekommt Pseudonyme.
		summary: event.locals.mcpAlias?.text(summary),
		expiresAt: row.expiresAt.toISOString(),
		message: `Nothing has happened yet. This reaches team members directly, so the user approves it in TMK-Bot themselves: give them the approvalUrl. You cannot approve it. The link is valid for ${VALID_HOURS} hours; approval_status tells you how it ended.`
	};
}

export type ApprovalStatus = 'pending' | 'approved' | 'rejected' | 'expired';

export const statusOf = (row: { decision: string | null; expiresAt: Date }): ApprovalStatus =>
	(row.decision as ApprovalStatus | null) ?? (row.expiresAt <= new Date() ? 'expired' : 'pending');

/** Eine Anfrage - nur für die Person, für die der Assistent sie gestellt hat. */
export async function getApproval(id: string, email: string | null) {
	if (!/^[0-9a-f-]{36}$/i.test(id) || !email) error(404, 'Diese Anfrage gibt es nicht.');
	const [row] = await db.select().from(mcpApprovals).where(eq(mcpApprovals.id, id));
	if (!row || row.email !== email) error(404, 'Diese Anfrage gibt es nicht.');
	return row;
}

/** Mit den Rechten der Person, beschränkt auf den Jahrgang der Veranstaltung - wie beim Assistenten. */
async function inEdition(event: RequestEvent, eventId: number): Promise<RequestEvent> {
	const { editionId } = await getEvent(eventId);
	const ids = (await listEvents()).filter((e) => e.editionId === editionId).map((e) => e.id);
	const access = narrowAccess(event.locals.access, ids);
	return { ...event, locals: { ...event.locals, access } };
}

async function execute(
	event: RequestEvent,
	eventId: number,
	tool: string,
	args: Record<string, unknown>
) {
	if (tool === 'send_day_plans')
		return sendDayPlans(event.locals.access, eventId, {
			...(args as unknown as SendInput),
			confirm: true
		});
	const found = mutationTools(schemaOf(event)).tools.find((t) => t.name === tool);
	if (!found) error(400, `Unbekannte Aktion ${tool}.`);
	const { document, variables } = mutationDocument(found, args, eventId);
	return (await run(event, document, variables, 'mutation'))[tool];
}

/** Freigeben oder ablehnen. Jede Anfrage genau einmal, nur solange sie gilt. */
export async function decide(event: RequestEvent, id: string, approve: boolean) {
	const own = await getApproval(id, event.locals.email);
	const [row] = await db
		.update(mcpApprovals)
		.set({ decision: approve ? 'approved' : 'rejected', decidedAt: new Date() })
		.where(
			and(
				eq(mcpApprovals.id, own.id),
				isNull(mcpApprovals.decision),
				gt(mcpApprovals.expiresAt, new Date())
			)
		)
		.returning();
	if (!row) error(409, 'Diese Anfrage ist schon entschieden oder abgelaufen.');
	if (!approve) return;

	let result: unknown;
	let outcome: 'ok' | 'refused' | 'error' = 'ok';
	try {
		result = await execute(
			await inEdition(event, row.eventId),
			row.eventId,
			row.tool,
			row.arguments
		);
	} catch (e) {
		const message =
			e instanceof McpRefusal ? e.message : (e as { body?: { message?: string } })?.body?.message;
		if (!message) console.error('Approved MCP action failed', e);
		outcome = message ? 'refused' : 'error';
		result = { error: message ?? 'Unerwarteter Fehler.' };
	}
	await db.update(mcpApprovals).set({ result }).where(eq(mcpApprovals.id, row.id));
	const { editionId } = await getEvent(row.eventId);
	await db
		.insert(mcpCalls)
		.values({
			editionId,
			eventId: row.eventId,
			email: row.email,
			client: row.client,
			tool: row.tool,
			arguments: { ...row.arguments, approval: row.id },
			outcome,
			message: outcome === 'ok' ? 'In TMK-Bot freigegeben' : (result as { error: string }).error
		})
		.catch((e) => console.error('Writing the MCP log failed', e));
}
