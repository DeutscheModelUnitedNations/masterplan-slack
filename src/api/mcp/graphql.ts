// GraphQL für KI-Assistenten, im Prozess über yoga: derselbe Kontext (event.locals, schon auf den
// Jahrgang beschränkt), dieselben Regeln, Guards und Fehlermeldungen wie /api/graphql. Was
// zurückgeht, ist geschwärzt (redact.ts).
import {
	getNamedType,
	isEnumType,
	isInputObjectType,
	isObjectType,
	parse,
	type DocumentNode,
	type GraphQLSchema,
	type OperationDefinitionNode
} from 'graphql';
import type { RequestEvent } from '@sveltejs/kit';
import { yoga } from '#api/yoga.ts';
import { classify, forbiddenFilter, fragmentsOf, redactResult } from './redact';

/** Eine Ablehnung, deren Meldung der Assistent sehen soll (kein Fehler des Servers). */
export class McpRefusal extends Error {}

export const schemaOf = (event: RequestEvent): GraphQLSchema => yoga.getEnveloped(event).schema;

/** Führt ein Dokument mit den Rechten des Aufrufs aus und liefert das geschwärzte Ergebnis. */
export async function run(
	event: RequestEvent,
	document: DocumentNode,
	variables: Record<string, unknown>,
	allowed: 'query' | 'mutation'
) {
	const envelop = yoga.getEnveloped(event);
	const operations = document.definitions.filter(
		(d): d is OperationDefinitionNode => d.kind === 'OperationDefinition'
	);
	if (operations.length !== 1) throw new McpRefusal('Send exactly one operation.');
	const [operation] = operations;
	if (operation.operation !== allowed)
		throw new McpRefusal(
			allowed === 'query'
				? 'Only queries. Changes go through the dedicated tools.'
				: 'Only mutations.'
		);
	const problems = envelop.validate(envelop.schema, document);
	if (problems.length)
		throw new McpRefusal(problems.map((p: { message: string }) => p.message).join('\n'));
	const fragments = fragmentsOf(document);
	const forbidden = forbiddenFilter(operation, fragments, variables);
	if (forbidden) throw new McpRefusal(forbidden);
	const result = await envelop.execute({
		schema: envelop.schema,
		document,
		variableValues: variables,
		contextValue: await envelop.contextFactory()
	});
	if (Symbol.asyncIterator in result) throw new McpRefusal('Streaming results are not supported.');
	if (result.errors?.length)
		throw new McpRefusal(result.errors.map((e: { message: string }) => e.message).join('\n'));
	return redactResult(
		envelop.schema,
		operation,
		fragments,
		(result.data ?? {}) as Record<string, unknown>,
		// aboutEvent setzt es; ohne gibt es keine Namen zu sehen.
		event.locals.mcpAlias ??
			Object.assign(() => '[redacted]', {
				text: () => '[redacted]',
				restore: (t: string) => t
			})
	);
}

export function runQuery(event: RequestEvent, source: string, variables: Record<string, unknown>) {
	let document: DocumentNode;
	try {
		document = parse(source);
	} catch (e) {
		throw new McpRefusal(`The query does not parse: ${(e as Error).message}`);
	}
	return run(event, document, variables, 'query');
}

const typeString = (t: { toString(): string }) => t.toString();

/**
 * Das Schema für graphql_query: ohne Typ die Abfragen der Wurzel mit Argumenten, mit Typ dessen
 * Felder (geschwärzte und gekürzte markiert) bzw. die Felder eines Eingabetyps oder die Werte eines Enums.
 */
export function describe(schema: GraphQLSchema, typeName?: string) {
	const mark = (type: string, field: string, scalar: string) => {
		const c = classify(type, field, scalar);
		return c === 'redact' ? ' [redacted]' : c === 'name' ? ' [pseudonym]' : '';
	};
	const name = typeName ?? schema.getQueryType()!.name;
	const type = schema.getType(name);
	if (!type) throw new McpRefusal(`There is no type ${name}.`);
	if (isObjectType(type))
		return Object.values(type.getFields())
			.map((f) => {
				const args = f.args.length
					? `(${f.args.map((a) => `${a.name}: ${typeString(a.type)}`).join(', ')})`
					: '';
				const note = f.description ? `  # ${f.description.replace(/\s+/g, ' ')}` : '';
				return `${f.name}${args}: ${typeString(f.type)}${mark(type.name, f.name, getNamedType(f.type).name)}${note}`;
			})
			.join('\n');
	if (isInputObjectType(type))
		return Object.values(type.getFields())
			.map((f) => `${f.name}: ${typeString(f.type)}`)
			.join('\n');
	if (isEnumType(type))
		return type
			.getValues()
			.map((v) => v.name)
			.join(', ');
	return `${name} is a scalar.`;
}
