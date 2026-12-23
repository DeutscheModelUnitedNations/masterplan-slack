// Die Tools aus den freigegebenen Mutationen (mcpTool.ts): jedes nimmt eventId (die Veranstaltung,
// um die es geht; hat die Mutation selbst eine eventId, ist es dieselbe), die Argumente der Mutation
// ohne Personendaten. Wo die Änderung Leute außerhalb des Teams erreicht, braucht sie eine Freigabe
// in TMK-Bot (approval.ts).
import {
	getNamedType,
	isEnumType,
	isInputObjectType,
	isListType,
	isNonNullType,
	isObjectType,
	parse,
	type GraphQLArgument,
	type GraphQLField,
	type GraphQLInputType,
	type GraphQLSchema
} from 'graphql';
import { classify } from './redact';
import { mcpOptionsOf, type McpToolOptions } from './mcpTool';
import { reachesRiders } from './riders';

type JsonSchema = Record<string, unknown>;

// Diese Skalare tragen nie Personendaten; alles andere (String, JSON) nur mit textArguments.
const PLAIN = new Set(['Int', 'Float', 'Boolean', 'ID', 'Date', 'DateTime']);

function isPlain(type: GraphQLInputType, seen = new Set<string>()): boolean {
	const named = getNamedType(type);
	if (isEnumType(named) || PLAIN.has(named.name)) return true;
	if (!isInputObjectType(named)) return false;
	if (seen.has(named.name)) return true;
	seen.add(named.name);
	return Object.values(named.getFields()).every((f) => isPlain(f.type, seen));
}

function jsonSchemaOf(type: GraphQLInputType): JsonSchema {
	if (isNonNullType(type)) return jsonSchemaOf(type.ofType);
	if (isListType(type)) return { type: 'array', items: jsonSchemaOf(type.ofType) };
	if (isEnumType(type)) return { type: 'string', enum: type.getValues().map((v) => v.name) };
	if (isInputObjectType(type)) {
		const fields = Object.values(type.getFields());
		return {
			type: 'object',
			properties: Object.fromEntries(fields.map((f) => [f.name, jsonSchemaOf(f.type)])),
			required: fields.filter((f) => isNonNullType(f.type)).map((f) => f.name),
			additionalProperties: false
		};
	}
	return (
		{ Int: { type: 'integer' }, Float: { type: 'number' }, Boolean: { type: 'boolean' }, JSON: {} }[
			type.name
		] ?? { type: 'string' }
	);
}

export interface MutationTool {
	name: string;
	description: string;
	inputSchema: JsonSchema;
	options: McpToolOptions;
	field: GraphQLField<unknown, unknown>;
	/** Die Argumente, die das Tool annimmt und weitergibt (eventId gehört dem Tool). */
	args: GraphQLArgument[];
}

/** Alle freigegebenen Mutationen als Tools, und was an Freigaben nicht geht (Fehler beim Bauen). */
export function mutationTools(schema: GraphQLSchema): {
	tools: MutationTool[];
	problems: string[];
} {
	const tools: MutationTool[] = [];
	const problems: string[] = [];
	for (const field of Object.values(schema.getMutationType()?.getFields() ?? {})) {
		const options = mcpOptionsOf(field.extensions);
		if (!options) continue;
		const text = options.textArguments ?? [];
		const unknown = text.find((n) => !field.args.some((a) => a.name === n));
		if (unknown) problems.push(`${field.name} has no argument ${unknown}`);
		const args = field.args.filter((a) => isPlain(a.type) || text.includes(a.name));
		const missing = field.args.find((a) => !args.includes(a) && isNonNullType(a.type));
		if (missing) {
			problems.push(`${field.name} needs ${missing.name}, which an assistant may not pass`);
			continue;
		}
		const own = args.filter((a) => a.name !== 'eventId');
		const hidden = field.args.filter((a) => !args.includes(a)).map((a) => a.name);
		const nullable = (a: GraphQLArgument) =>
			isNonNullType(a.type)
				? jsonSchemaOf(a.type)
				: { anyOf: [jsonSchemaOf(a.type), { type: 'null' }] };
		tools.push({
			name: field.name,
			description: [
				options.description ?? field.description ?? field.name,
				hidden.length ? `Not available to assistants: ${hidden.join(', ')}.` : '',
				options.outward
					? 'This can reach people outside the team: then nothing happens until the user approves it in TMK-Bot (the answer has the link).'
					: '',
				options.riders
					? "While an event's shuttle messages are live, a change that touches a shuttle reaches its riders: then nothing happens until the user approves it in TMK-Bot (the answer has the link)."
					: ''
			]
				.filter(Boolean)
				.join(' '),
			inputSchema: {
				type: 'object',
				properties: {
					eventId: { type: 'integer', description: 'The event this change is about (see whoami).' },
					...Object.fromEntries(own.map((a) => [a.name, nullable(a)]))
				},
				required: ['eventId', ...own.filter((a) => isNonNullType(a.type)).map((a) => a.name)],
				additionalProperties: false
			},
			options,
			field,
			args
		});
	}
	return { tools, problems };
}

/** Ob der Aufruf erst in TMK-Bot freigegeben werden muss. args mit eventId. */
export const needsApproval = async (tool: MutationTool, args: Record<string, unknown>) =>
	tool.options.outward === true ||
	(typeof tool.options.outward === 'function' && tool.options.outward(args)) ||
	(!!tool.options.riders && (await reachesRiders(tool.options.riders(args))));

/** Das Mutationsdokument eines Aufrufs: nur übergebene Argumente, als Antwort die sichtbaren Felder. */
export function mutationDocument(
	tool: MutationTool,
	input: Record<string, unknown>,
	eventId: number
) {
	const passed = tool.args.filter((a) => a.name === 'eventId' || input[a.name] !== undefined);
	const variables = Object.fromEntries(
		passed.map((a) => [a.name, a.name === 'eventId' ? eventId : input[a.name]])
	);
	const defs = passed.map((a) => `$${a.name}: ${a.type.toString()}`).join(', ');
	const call = passed.map((a) => `${a.name}: $${a.name}`).join(', ');
	const type = getNamedType(tool.field.type);
	const leaves = isObjectType(type)
		? Object.values(type.getFields()).filter(
				(f) =>
					!isObjectType(getNamedType(f.type)) &&
					!f.args.length &&
					classify(type.name, f.name, getNamedType(f.type).name) === 'visible'
			)
		: [];
	const selection = isObjectType(type)
		? ` { ${leaves.map((f) => f.name).join(' ') || '__typename'} }`
		: '';
	return {
		document: parse(
			`mutation${defs ? `(${defs})` : ''} { ${tool.name}${call ? `(${call})` : ''}${selection} }`
		),
		variables
	};
}
