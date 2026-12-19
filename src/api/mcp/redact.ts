// Was ein KI-Assistent von einem GraphQL-Ergebnis sieht. Grundsatz: Text- und JSON-Felder sind
// geschwärzt, außer sie stehen hier als sichtbar (fail-closed - ein neues Feld verrät nichts, bis es
// eingetragen ist). Namen von Personen kommen gekürzt: alles außer dem letzten Wort, das nur als
// Anfangsbuchstabe ("Anna Maria Müller" → "Anna Maria M."). Zahlen, Wahrheitswerte, Datumsangaben
// und Enums sind sichtbar.
// Ohne Server-Importe, damit scripts/check-redact.ts es direkt prüfen kann.
import {
	getNamedType,
	isObjectType,
	Kind,
	valueFromASTUntyped,
	type FieldNode,
	type FragmentDefinitionNode,
	type GraphQLObjectType,
	type GraphQLSchema,
	type OperationDefinitionNode,
	type SelectionSetNode
} from 'graphql';

export const REDACTED = '[redacted]';

export type FieldClass = 'visible' | 'name' | 'json' | 'redact';

// Typ.Feld → Klasse. Nicht aufgeführte String-/JSON-Felder sind geschwärzt.
const FIELDS: Record<string, FieldClass> = {
	'Address.countryCode': 'visible',
	'Address.locality': 'visible',
	'Address.postalCode': 'visible',
	'Address.region': 'visible',
	'Address.streetAddress': 'visible',
	'Events.name': 'visible',
	'Events.project': 'visible',
	'Events.shuttleAlertChannel': 'visible',
	'GeocodeResult.name': 'visible',
	'Groups.name': 'visible',
	'Locations.address': 'visible',
	'Locations.name': 'visible',
	'MessageEntry.kind': 'visible',
	'MessageEntry.matchQuality': 'visible',
	'MessageEntry.matchedBy': 'visible',
	'MessageEntry.personName': 'name',
	'MessageEntry.nameSlack': 'name',
	'Mutedwarnings.key': 'visible',
	'People.name': 'name',
	'People.presences': 'json',
	'Roles.name': 'visible',
	'Roles.permissions': 'visible',
	'Scheduledays.label': 'visible',
	'Scheduleitems.endTime': 'visible',
	'Scheduleitems.time': 'visible',
	'Scheduleitems.timeNote': 'visible',
	'Scheduleitems.title': 'visible',
	'SlackStatus.age': 'visible',
	'SlackStatus.team': 'visible',
	'SlackStatus.user': 'visible',
	'SlackStatus.workspace': 'visible',
	'SlackUser.realName': 'name',
	'Vehicles.availableFrom': 'visible',
	'Vehicles.availableUntil': 'visible',
	'Vehicles.name': 'visible',
	'Vehicles.plate': 'visible',
	'Query.drivingRoute': 'json',
	'Query.lagebild': 'json',
	'Query.shuttlePeople': 'json',
	'Query.transferDraft': 'json',
	'Query.vehicleTrips': 'json'
};

const TEXT_SCALARS = new Set(['String', 'JSON']);

export function classify(typeName: string, fieldName: string, scalarName: string): FieldClass {
	return (
		FIELDS[`${typeName}.${fieldName}`] ?? (TEXT_SCALARS.has(scalarName) ? 'redact' : 'visible')
	);
}

/** "Anna Maria Müller" → "Anna Maria M."; ein einzelnes Wort bleibt. */
export function maskName(name: string): string {
	const words = name.trim().split(/\s+/).filter(Boolean);
	if (words.length < 2) return words.join(' ');
	const last = words.pop()!;
	return `${words.join(' ')} ${[...last][0].toUpperCase()}.`;
}

// Namenslisten an Programmpunkten (Team-Info, Fahrer*innen)
const NAME_ARRAYS = new Set(['team', 'drivers']);
// In JSON-Feldern (Lagebild, Shuttle-Personen …): diese Schlüssel sind Personendaten.
const JSON_REDACT = new Set([
	'email',
	'departedBy',
	'arrivedBy',
	'updatedBy',
	'mutedBy',
	'slackId'
]);

/**
 * Schwärzt ein JSON-Feld: Schlüssel aus JSON_REDACT; `name` und `text` an Objekten mit `personId`
 * bzw. `name` in Personenlisten (`maskNames`) werden gekürzt; ein `text` neben `parts` (Warnungen)
 * wird aus den gekürzten Teilen neu gebildet.
 */
export function redactJson(value: unknown, maskNames = false): unknown {
	if (Array.isArray(value)) return value.map((v) => redactJson(v, maskNames));
	if (!value || typeof value !== 'object') return value;
	const out: Record<string, unknown> = {};
	const person = 'personId' in value || maskNames;
	for (const [k, v] of Object.entries(value)) {
		if (JSON_REDACT.has(k)) out[k] = v == null ? v : REDACTED;
		else if (NAME_ARRAYS.has(k) && Array.isArray(v))
			out[k] = v.map((n) => (typeof n === 'string' ? maskName(n) : n));
		else if (
			person &&
			(k === 'name' || (k === 'text' && !('parts' in value))) &&
			typeof v === 'string'
		)
			out[k] = maskName(v);
		else out[k] = redactJson(v, k === 'people' ? true : false);
	}
	if (Array.isArray(out.parts) && typeof out.text === 'string')
		out.text = (out.parts as unknown[])
			.map((p) => (typeof p === 'string' ? p : ((p as { text?: string })?.text ?? '')))
			.join('');
	return out;
}

// Personenlisten in JSON-Feldern, deren `name` ohne personId daneben steht.
const NAME_LISTS = new Set(['Query.shuttlePeople']);

function redactValue(cls: FieldClass, value: unknown, key: string): unknown {
	if (value == null) return value;
	if (cls === 'visible') return value;
	if (cls === 'redact')
		return Array.isArray(value) ? value.map((v) => (v == null ? v : REDACTED)) : REDACTED;
	if (cls === 'name')
		return Array.isArray(value)
			? value.map((v) => (typeof v === 'string' ? maskName(v) : v))
			: typeof value === 'string'
				? maskName(value)
				: REDACTED;
	return redactJson(value, NAME_LISTS.has(key));
}

type Fragments = Record<string, FragmentDefinitionNode>;

// Alle Felder einer Auswahl, auch aus Fragmenten (das Schema kennt keine Unions/Interfaces).
function fieldsOf(set: SelectionSetNode, fragments: Fragments, out: FieldNode[] = []): FieldNode[] {
	for (const s of set.selections) {
		if (s.kind === Kind.FIELD) out.push(s);
		else if (s.kind === Kind.INLINE_FRAGMENT) fieldsOf(s.selectionSet, fragments, out);
		else if (fragments[s.name.value])
			fieldsOf(fragments[s.name.value].selectionSet, fragments, out);
	}
	return out;
}

function redactObject(
	schema: GraphQLSchema,
	type: GraphQLObjectType,
	set: SelectionSetNode,
	data: Record<string, unknown>,
	fragments: Fragments
): Record<string, unknown> {
	const out: Record<string, unknown> = { ...data };
	for (const node of fieldsOf(set, fragments)) {
		const key = node.alias?.value ?? node.name.value;
		if (!(key in data) || node.name.value === '__typename') continue;
		const field = type.getFields()[node.name.value];
		if (!field) continue;
		const named = getNamedType(field.type);
		const value = data[key];
		if (isObjectType(named) && node.selectionSet) {
			const sub = (v: unknown) =>
				v && typeof v === 'object'
					? redactObject(schema, named, node.selectionSet!, v as Record<string, unknown>, fragments)
					: v;
			out[key] = Array.isArray(value) ? value.map(sub) : sub(value);
		} else {
			out[key] = redactValue(
				classify(type.name, field.name, named.name),
				value,
				`${type.name}.${field.name}`
			);
		}
	}
	return out;
}

export function fragmentsOf(document: { definitions: readonly { kind: string }[] }): Fragments {
	return Object.fromEntries(
		(
			document.definitions.filter(
				(d) => d.kind === Kind.FRAGMENT_DEFINITION
			) as FragmentDefinitionNode[]
		).map((f) => [f.name.value, f])
	);
}

/** Schwärzt das Ergebnis einer Operation entlang ihrer Auswahl. */
export function redactResult(
	schema: GraphQLSchema,
	operation: OperationDefinitionNode,
	fragments: Fragments,
	data: Record<string, unknown>
) {
	const root =
		operation.operation === 'mutation' ? schema.getMutationType() : schema.getQueryType();
	return root ? redactObject(schema, root, operation.selectionSet, data, fragments) : {};
}

// Filtern/Sortieren nach diesen Feldern könnte Geschwärztes erraten lassen - auch bei Gruppen- oder
// Ortsnamen gesperrt, weil der Schlüssel gleich heißt (den Rest filtert der Assistent selbst).
const UNFILTERABLE = new Set([
	'name',
	'email',
	'departedBy',
	'arrivedBy',
	'updatedBy',
	'mutedBy',
	'slackId',
	'realName',
	'label',
	'personName',
	'nameSlack',
	'messageHead',
	'messageBody',
	'plan'
]);

function keysDeep(value: unknown, out: Set<string> = new Set()): Set<string> {
	if (Array.isArray(value)) value.forEach((v) => keysDeep(v, out));
	else if (value && typeof value === 'object')
		for (const [k, v] of Object.entries(value)) {
			out.add(k);
			keysDeep(v, out);
		}
	return out;
}

/** Ein where-/orderBy-Argument, das nach Personendaten filtert; undefined = in Ordnung. */
export function forbiddenFilter(
	operation: OperationDefinitionNode,
	fragments: Fragments,
	given: Record<string, unknown>
): string | undefined {
	// Standardwerte der Variablen gelten bei der Ausführung genauso.
	const variables = {
		...Object.fromEntries(
			(operation.variableDefinitions ?? [])
				.filter((d) => d.defaultValue)
				.map((d) => [d.variable.name.value, valueFromASTUntyped(d.defaultValue!)])
		),
		...given
	};
	const visit = (set: SelectionSetNode): string | undefined => {
		for (const node of fieldsOf(set, fragments)) {
			for (const arg of node.arguments ?? []) {
				if (!['where', 'orderBy'].includes(arg.name.value)) continue;
				const hit = [...keysDeep(valueFromASTUntyped(arg.value, variables))].find((k) =>
					UNFILTERABLE.has(k)
				);
				if (hit)
					return `Filtering or sorting by "${hit}" is not allowed (it could reveal redacted data). Fetch the rows and filter them yourself.`;
			}
			if (node.selectionSet) {
				const found = visit(node.selectionSet);
				if (found) return found;
			}
		}
	};
	return visit(operation.selectionSet);
}
