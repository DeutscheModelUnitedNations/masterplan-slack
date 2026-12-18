// Der MCP-Server für KI-Assistenten (/mcp): eine Instanz je Anfrage, mit den Rechten der Person, die
// den Assistenten verbunden hat. Jedes Tool außer whoami nennt die Veranstaltung, um die es geht; der
// Aufruf läuft nur, wenn die Person dort ai.use hat, und dann mit Rechten, die auf den Jahrgang dieser
// Veranstaltung beschränkt sind (narrowAccess). Jeder solche Aufruf landet im Protokoll des Jahrgangs.
import { McpServer, type CallToolResult } from '@modelcontextprotocol/server';
import type { RequestEvent } from '@sveltejs/kit';
import { z } from 'zod';
import { can, narrowAccess, PERMISSIONS, type Access } from '$lib/permissions';
import { eventLabel } from '$lib/types';
import { listEvents } from '$api/services/events';
import { db, schema } from '$api/db/db';
import type { McpPrincipal } from './oauth';

const INSTRUCTIONS = `TMK-Bot holds the conference schedules ("Masterplan") of DMUN e.V. projects (DMUN, MUN-SH, MUNBW): events with days and schedule items, the people of an edition (a project's year), groups, locations, shuttles with vehicles, and sending each person their daily plan as a Slack DM.

You act with the account of the person who connected you, with exactly their rights, and only in editions where they hold the permission to use AI assistants.

Start with whoami: it lists the events you can work in and the person's permissions there. Every other tool takes the eventId it is about; you then reach that event's whole edition and nothing else.

Personal data is limited: people's names read as first names plus the initial of the last name ("Anna Maria M."); emails, Slack ids and who changed something read "[redacted]". Tools never take names or emails, and you cannot filter by them. Do not ask the user to paste personal data into the conversation. Creating, renaming and merging people, roles, imports and deleting events are done in the app.

Changes that reach people outside the team (live Slack messages, making a planned day visible to participants) answer with a preview first: show it to the user and call again with confirm: true only once they agreed.

Answer the user in their language (usually German).`;

export const REDACTED = '[redacted]';

export class McpRefusal extends Error {}

export interface ToolCall {
	event: RequestEvent;
	principal: McpPrincipal;
	/** Die Rechte der Person, frisch geladen für diese Anfrage. */
	access: Access;
}

export const text = (value: unknown): CallToolResult => ({ content: [{ type: 'text', text: JSON.stringify(value, null, 1) }] });
export const refusal = (message: string): CallToolResult => ({ content: [{ type: 'text', text: message }], isError: true });

// SvelteKits error() wirft { status, body: { message } } - die Meldung ist für Menschen formuliert und passt.
function failureOf(e: unknown): { outcome: 'refused' | 'error'; message: string } {
	if (e instanceof McpRefusal) return { outcome: 'refused', message: e.message };
	const body = (e as { body?: { message?: unknown }; status?: number })?.body;
	if (typeof body?.message === 'string') return { outcome: 'refused', message: body.message };
	console.error('MCP tool failed', e);
	return { outcome: 'error', message: 'Unexpected error.' };
}

/** Die Veranstaltungen, in denen die Person einen Assistenten nutzen darf. */
export async function usableEvents(access: Access) {
	return (await listEvents()).filter((e) => can(access, 'ai.use', e.id));
}

/**
 * Ein Tool-Aufruf zu einer Veranstaltung: prüft ai.use, beschränkt die Rechte auf deren Jahrgang
 * (event.locals, das lesen Kontext und Guards), führt `fn` aus und protokolliert, wie es ausging.
 * Ein abgelehnter Aufruf zu einer fremden Veranstaltung wird nicht protokolliert - das Protokoll
 * gehört dem Jahrgang.
 */
export async function aboutEvent(call: ToolCall, tool: string, eventId: number, args: Record<string, unknown>, fn: () => Promise<unknown>): Promise<CallToolResult> {
	const events = await usableEvents(call.access);
	const target = events.find((e) => e.id === eventId);
	if (!target) return refusal('This event is not available: it does not exist or you may not use AI assistants there. Call whoami for the events you can work in.');
	const { locals } = call.event;
	const before = { access: locals.access, email: locals.email };
	locals.access = narrowAccess(
		call.access,
		events.filter((e) => e.editionId === target.editionId).map((e) => e.id)
	);
	locals.email = call.principal.email;
	let result: CallToolResult;
	let outcome: 'ok' | 'refused' | 'error' = 'ok';
	let message: string | null = null;
	try {
		result = text(await fn());
	} catch (e) {
		({ outcome, message } = failureOf(e));
		result = refusal(message);
	} finally {
		Object.assign(locals, before);
	}
	await db
		.insert(schema.mcpCalls)
		.values({ editionId: target.editionId, eventId, email: call.principal.email, client: call.principal.clientName, tool, arguments: args, outcome, message })
		.catch((e) => console.error('Writing the MCP log failed', e));
	return result;
}

export const eventIdSchema = z.number().int().positive().describe('The event (see whoami).');
const READ_ONLY = { readOnlyHint: true, openWorldHint: false };

export function createMcpServer(call: ToolCall) {
	const server = new McpServer({ name: 'tmk-bot', version: '1.0.0' }, { instructions: INSTRUCTIONS });

	server.registerTool(
		'whoami',
		{
			description: "The events you can work in (newest first), each with its edition and the connected person's permissions there.",
			inputSchema: z.object({}),
			annotations: READ_ONLY
		},
		async () => {
			const events = await usableEvents(call.access);
			return text({
				events: events.map((e) => ({
					eventId: e.id,
					label: eventLabel(e),
					project: e.project,
					year: e.year,
					kind: e.kind,
					editionId: e.editionId,
					permissions: PERMISSIONS.filter((p) => can(call.access, p, e.id))
				})),
				note: events.length ? undefined : 'No events: the person holds the permission "KI-Assistent nutzen" nowhere. A role manager assigns it in the app (Rollen).'
			});
		}
	);

	return server;
}
