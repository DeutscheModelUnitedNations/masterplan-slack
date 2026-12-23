// Der MCP-Server für KI-Assistenten (/mcp): eine Instanz je Anfrage, mit den Rechten der Person, die
// den Assistenten verbunden hat. Jedes Tool außer whoami nennt die Veranstaltung, um die es geht; der
// Aufruf läuft nur, wenn die Person dort ai.use hat, und dann mit Rechten, die auf den Jahrgang dieser
// Veranstaltung beschränkt sind (narrowAccess). Jeder solche Aufruf landet im Protokoll des Jahrgangs.
import {
	fromJsonSchema,
	McpServer,
	type CallToolResult,
	type JsonSchemaType
} from '@modelcontextprotocol/server';
import type { RequestEvent } from '@sveltejs/kit';
import { eq } from 'drizzle-orm';
import { z } from 'zod';
import { can, narrowAccess, PERMISSIONS, type Access } from '#lib/permissions.ts';
import { eventLabel } from '#lib/types.ts';
import { listEvents } from '#api/services/events.ts';
import { db, schema } from '#api/db/db.ts';
import { describe, McpRefusal, run, runQuery, schemaOf } from './graphql';
import { requestApproval, statusOf } from './approval';
import { mutationDocument, mutationTools, needsApproval } from './mutations';
import { sendDayPlans } from './send';
import { realNames } from './text';
import { editionAliases } from './alias';
import type { McpPrincipal } from './auth';
import { redactJson } from './redact';

const INSTRUCTIONS = `TMK-Bot holds the conference schedules ("Masterplan") of DMUN e.V. projects (DMUN, MUN-SH, MUNBW): events with days and schedule items, the people of an edition (a project's year), groups, locations, shuttles with vehicles, and sending each person their daily plan as a Slack DM.

You act with the account of the person who connected you, with exactly their rights, and only in editions where they hold the permission to use AI assistants.

Start with whoami: it lists the events you can work in and the person's permissions there. Every other tool takes the eventId it is about; you then reach that event's whole edition and nothing else.

Personal data is limited: people's names read as made-up animal + plant names with the same initials ("Anna Maria Müller" → "Amsel Mangold"). They are invented, not real names, and the same for one person everywhere in an edition (people list, team and driver lists, warnings, Slack matches), so you can count, compare and group by them. Names inside titles and notes are replaced the same way ("[Name]" where a single first or last name fits several people); when you write such a text back, TMK-Bot puts the real names in again, and a field you send exactly as you read it stays as it is. Licence plates read "[redacted]". Refer to people by pseudonym when talking to the user: TMK-Bot's people search finds a person by it. Emails, Slack ids and who changed something read "[redacted]". Tools never take names or emails, and you cannot filter by them. Do not ask the user to paste personal data into the conversation. Creating, renaming and merging people, roles, imports and deleting events are done in the app.

Changes that reach people outside the team (live Slack messages, changing a shuttle while its messages are live, making a planned day visible to participants) never happen through you: the tool answers with an approvalUrl, and the user approves or rejects it in TMK-Bot themselves. Give them the link; approval_status tells you how it ended.

Answer the user in their language (usually German).`;

export interface ToolCall {
	event: RequestEvent;
	principal: McpPrincipal;
	/** Die Rechte der Person, frisch geladen für diese Anfrage. */
	access: Access;
}

export const text = (value: unknown): CallToolResult => ({
	content: [{ type: 'text', text: JSON.stringify(value, null, 1) }]
});
export const refusal = (message: string): CallToolResult => ({
	content: [{ type: 'text', text: message }],
	isError: true
});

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
// fn bekommt eine eigene Kopie des Requests mit den auf den Jahrgang beschränkten Rechten: Aufrufe
// eines JSON-RPC-Batches laufen parallel, das gemeinsame event.locals darf keiner umschreiben.
export async function aboutEvent(
	call: ToolCall,
	tool: string,
	eventId: number,
	args: Record<string, unknown>,
	fn: (event: RequestEvent) => Promise<unknown>
): Promise<CallToolResult> {
	const events = await usableEvents(call.access);
	const target = events.find((e) => e.id === eventId);
	if (!target)
		return refusal(
			'This event is not available: it does not exist or you may not use AI assistants there. Call whoami for the events you can work in.'
		);
	const access = narrowAccess(
		call.access,
		events.filter((e) => e.editionId === target.editionId).map((e) => e.id)
	);
	const event: RequestEvent = {
		...call.event,
		locals: {
			...call.event.locals,
			access,
			email: call.principal.email,
			mcpAlias: await editionAliases(target.editionId)
		}
	};
	let result: CallToolResult;
	let outcome: 'ok' | 'refused' | 'error' = 'ok';
	let message: string | null = null;
	try {
		result = text(await fn(event));
	} catch (e) {
		({ outcome, message } = failureOf(e));
		// Meldungen der App nennen Personen beim Namen.
		message = event.locals.mcpAlias!.text(message);
		result = refusal(message);
	}
	await db
		.insert(schema.mcpCalls)
		.values({
			editionId: target.editionId,
			eventId,
			email: call.principal.email,
			client: call.principal.clientName,
			tool,
			arguments: args,
			outcome,
			message
		})
		.catch((e) => console.error('Writing the MCP log failed', e));
	return result;
}

export const eventIdSchema = z.number().int().positive().describe('The event (see whoami).');
const READ_ONLY = { readOnlyHint: true, openWorldHint: false };

export function createMcpServer(call: ToolCall) {
	const server = new McpServer(
		{ name: 'tmk-bot', version: '1.0.0' },
		{ instructions: INSTRUCTIONS }
	);

	server.registerTool(
		'whoami',
		{
			description:
				"The events you can work in (newest first), each with its edition and the connected person's permissions there.",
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
				note: events.length
					? undefined
					: 'No events: the person holds the permission "KI-Assistent nutzen" nowhere. A role manager assigns it in the app (Rollen).'
			});
		}
	);

	server.registerTool(
		'graphql_query',
		{
			description:
				'Runs one read-only GraphQL query in the edition of eventId, with the person\'s rights. Root queries take ids (eventId, dayId, itemId …): see graphql_schema. Person names are invented aliases (animal + plant with the person\'s initials, e.g. "Amsel Mangold"), not real names, also inside titles and notes; other personal text comes back redacted; filtering or sorting by them is refused. Lagebild (shuttle situation) needs dayId, date (YYYY-MM-DD) and minutes since midnight.',
			inputSchema: z.object({
				eventId: eventIdSchema,
				query: z.string().min(1).max(20_000).describe('The GraphQL query.'),
				variables: z.record(z.string(), z.unknown()).optional()
			}),
			annotations: READ_ONLY
		},
		({ eventId, query, variables }) =>
			aboutEvent(call, 'graphql_query', eventId, { query, variables }, (event) =>
				runQuery(event, query, variables ?? {})
			)
	);

	server.registerTool(
		'graphql_schema',
		{
			description:
				"Describes the GraphQL API for graphql_query. Without a type: the root queries with their arguments. With a type name: its fields (marked when redacted or shortened), an input type's fields or an enum's values.",
			inputSchema: z.object({
				type: z.string().min(1).optional().describe('A type name, e.g. Scheduleitems.')
			}),
			annotations: READ_ONLY
		},
		async ({ type }) => {
			try {
				return { content: [{ type: 'text', text: describe(schemaOf(call.event), type) }] };
			} catch (e) {
				return refusal(e instanceof McpRefusal ? e.message : 'Unexpected error.');
			}
		}
	);

	const { tools, problems } = mutationTools(schemaOf(call.event));
	if (problems.length) console.error('MCP mutation tools left out:', problems);
	for (const tool of tools) {
		server.registerTool(
			tool.name,
			{
				description: tool.description,
				inputSchema: fromJsonSchema<Record<string, unknown>>(tool.inputSchema as JsonSchemaType),
				annotations: {
					readOnlyHint: false,
					destructiveHint: tool.name.startsWith('delete'),
					openWorldHint: !!(tool.options.outward || tool.options.riders)
				}
			},
			(input) => {
				const { eventId, ...given } = input as { eventId: number } & Record<string, unknown>;
				return aboutEvent(call, tool.name, eventId, given, async (event) => {
					const args = await realNames(tool, given, event.locals.mcpAlias!);
					if (await needsApproval(tool, { ...args, eventId }))
						return requestApproval(event, {
							eventId,
							tool: tool.name,
							args,
							client: call.principal.clientName
						});
					const { document, variables } = mutationDocument(tool, args, eventId);
					return (await run(event, document, variables, 'mutation'))[tool.name];
				});
			}
		);
	}

	server.registerTool(
		'send_day_plans',
		{
			description:
				'Sends each person their plan for a day as a Slack message, built by the server like the app\'s "Slack-Versand". live false (default): everything goes to the workspace\'s test channel. live true: direct messages, only to people with a certain Slack match; nothing is sent until the user approves it in TMK-Bot (the answer has the link and who would get a message). Names in the answer are invented aliases (animal + plant with the same initials), not real names. onlyChanges: only what changed since the last send of that kind. personIds: only these people.',
			inputSchema: z.object({
				eventId: eventIdSchema,
				dayId: z.number().int().positive(),
				live: z.boolean().optional(),
				onlyChanges: z.boolean().optional(),
				personIds: z.array(z.number().int().positive()).optional()
			}),
			annotations: { readOnlyHint: false, openWorldHint: true }
		},
		({ eventId, ...input }) =>
			aboutEvent(call, 'send_day_plans', eventId, input, async (event) => {
				const out = await sendDayPlans(event.locals.access, eventId, input);
				if (!('preview' in out)) return out;
				const { notSentUncertainSlackMatch, hint } = out;
				const recipients = out.recipients ?? [];
				if (!recipients.length)
					return {
						sent: 0,
						message: 'Nobody to send to (no included people, or none with a certain Slack match).',
						notSentUncertainSlackMatch
					};
				// Freigegeben wird genau diese Liste, nicht wer bis dahin noch dazukommt.
				const args = { ...input, personIds: recipients.map((r) => r.personId) };
				return {
					...(await requestApproval(event, {
						eventId,
						tool: 'send_day_plans',
						args,
						client: call.principal.clientName
					})),
					recipients,
					notSentUncertainSlackMatch,
					hint
				};
			})
	);

	server.registerTool(
		'approval_status',
		{
			description:
				'How an approval from a change that reaches people outside the team ended: pending, approved (with the result), rejected or expired.',
			inputSchema: z.object({ eventId: eventIdSchema, approvalId: z.string().uuid() }),
			annotations: READ_ONLY
		},
		({ eventId, approvalId }) =>
			aboutEvent(call, 'approval_status', eventId, { approvalId }, async (event) => {
				const [row] = await db
					.select()
					.from(schema.mcpApprovals)
					.where(eq(schema.mcpApprovals.id, approvalId));
				if (!row || row.email !== call.principal.email || row.eventId !== eventId)
					throw new McpRefusal('There is no such approval for this event.');
				return redactJson(
					{ status: statusOf(row), summary: row.summary, result: row.result ?? undefined },
					event.locals.mcpAlias!
				);
			})
	);

	return server;
}
