// Was ein KI-Assistent von einem GraphQL-Ergebnis sieht. Grundsatz: Text- und JSON-Felder sind
// geschwärzt, außer sie stehen hier als sichtbar (fail-closed - ein neues Feld verrät nichts, bis es
// eingetragen ist). Namen von Personen kommen als Pseudonym ("Amsel Mangold", gleiche Anfangsbuchstaben):
// aus dem Namen mit AUTH_OIDC_SECRET, also überall gleich (Personenliste, Team-Listen, Warnungen), aber
// ohne den Schlüssel nicht umkehrbar. Namen in sichtbarem Text (Titel, Notizen) werden ebenso ersetzt. In der App findet die Personensuche eine Person über ihr Pseudonym.
// Zahlen, Wahrheitswerte, Datumsangaben und Enums sind sichtbar.
// Ohne Server-Importe, damit scripts/check-redact.ts es direkt prüfen kann.
import { createHmac } from 'node:crypto';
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
	'People.alias': 'visible',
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
	'Vehicles.icon': 'visible',
	'Vehicles.name': 'visible',
	'Query.drivingRoute': 'json',
	'Query.lagebild': 'json',
	'Query.shuttlePeople': 'json',
	'Query.transferDraft': 'json',
	'Query.vehicleTrips': 'json'
};

// ID: rumble macht daraus jede Textspalte, die auf „id“ endet (People.slackId); echte ids sind Int.
const TEXT_SCALARS = new Set(['String', 'JSON', 'ID']);

export function classify(typeName: string, fieldName: string, scalarName: string): FieldClass {
	return (
		FIELDS[`${typeName}.${fieldName}`] ?? (TEXT_SCALARS.has(scalarName) ? 'redact' : 'visible')
	);
}

// Tier zum Anfangsbuchstaben des Vornamens, Pflanze zu dem des Nachnamens: erkennbar erfunden und
// ohne Geschlecht. Fehlt ein Buchstabe (X-Pflanze, Sonderzeichen), kommt ein Wort aus allen.
const ANIMALS: Record<string, string[]> = {
	A: ['Adler', 'Amsel', 'Ameise', 'Alpaka', 'Auerhahn', 'Axolotl', 'Antilope', 'Aal'],
	B: ['Biber', 'Bär', 'Bussard', 'Biene', 'Bison', 'Buntspecht', 'Barsch', 'Bergziege'],
	C: ['Chamäleon', 'Chinchilla', 'Capybara', 'Cobra'],
	D: ['Dachs', 'Delfin', 'Dohle', 'Dromedar', 'Drossel', 'Dingo'],
	E: ['Eule', 'Elch', 'Esel', 'Eisvogel', 'Eichhörnchen', 'Ente', 'Emu', 'Erdmännchen'],
	F: ['Fuchs', 'Falke', 'Fink', 'Flamingo', 'Frosch', 'Fischotter'],
	G: ['Gämse', 'Gans', 'Gecko', 'Giraffe', 'Gorilla', 'Grille', 'Gnu'],
	H: ['Hase', 'Hirsch', 'Habicht', 'Hamster', 'Hummel', 'Hering', 'Hai'],
	I: ['Igel', 'Iltis', 'Ibis', 'Impala'],
	J: ['Jaguar', 'Junikäfer', 'Jaguarundi'],
	K: ['Kranich', 'Koala', 'Kauz', 'Kiebitz', 'Krake', 'Kolibri', 'Kaninchen', 'Kormoran'],
	L: ['Luchs', 'Lerche', 'Lama', 'Libelle', 'Leopard', 'Lachs', 'Lemming'],
	M: ['Marder', 'Möwe', 'Maulwurf', 'Murmeltier', 'Meise', 'Mammut', 'Marienkäfer', 'Molch'],
	N: ['Nashorn', 'Nerz', 'Nachtigall', 'Nandu', 'Narwal', 'Nilpferd'],
	O: ['Otter', 'Okapi', 'Orca', 'Ozelot', 'Oryx', 'Opossum'],
	P: ['Pinguin', 'Panda', 'Pelikan', 'Puma', 'Pfau', 'Papagei', 'Pirol'],
	Q: ['Qualle', 'Quokka', 'Quetzal'],
	R: ['Rabe', 'Reh', 'Rotkehlchen', 'Robbe', 'Rentier', 'Reiher', 'Rochen'],
	S: ['Specht', 'Star', 'Seepferdchen', 'Schwan', 'Siebenschläfer', 'Storch', 'Steinbock'],
	T: ['Taube', 'Tiger', 'Tukan', 'Tapir', 'Turmfalke', 'Tintenfisch'],
	U: ['Uhu', 'Unke'],
	V: ['Vielfraß', 'Vogelspinne', 'Vikunja'],
	W: ['Wal', 'Wiesel', 'Waschbär', 'Wolf', 'Wachtel', 'Wombat', 'Waran'],
	X: ['Xerus'],
	Y: ['Yak'],
	Z: ['Zebra', 'Zaunkönig', 'Zeisig', 'Ziesel', 'Zander']
};
const PLANTS: Record<string, string[]> = {
	A: ['Ahorn', 'Akelei', 'Aster', 'Apfel', 'Alpenrose', 'Anis', 'Arnika', 'Aloe'],
	B: ['Birke', 'Buche', 'Bambus', 'Basilikum', 'Brombeere', 'Begonie', 'Brennnessel'],
	C: ['Chili', 'Christrose', 'Clematis', 'Chicorée', 'Cosmea'],
	D: ['Distel', 'Dahlie', 'Dill', 'Dattel', 'Drachenbaum'],
	E: ['Eiche', 'Efeu', 'Erle', 'Esche', 'Eibe', 'Enzian', 'Erdbeere', 'Edelweiß'],
	F: ['Farn', 'Fichte', 'Flieder', 'Feige', 'Fenchel', 'Fingerhut'],
	G: ['Ginster', 'Ginkgo', 'Gerbera', 'Gurke', 'Geranie', 'Ginseng'],
	H: ['Hasel', 'Holunder', 'Heide', 'Hortensie', 'Hopfen', 'Hibiskus', 'Himbeere'],
	I: ['Iris', 'Ingwer', 'Ilex', 'Immergrün'],
	J: ['Jasmin', 'Johannisbeere', 'Judasbaum', 'Jojoba'],
	K: ['Kastanie', 'Kiefer', 'Klee', 'Kamille', 'Krokus', 'Kürbis', 'Kaktus', 'Kirsche'],
	L: ['Linde', 'Lärche', 'Lavendel', 'Lilie', 'Lupine', 'Lorbeer', 'Löwenzahn'],
	M: ['Mohn', 'Minze', 'Magnolie', 'Mangold', 'Mistel', 'Myrte', 'Majoran', 'Mais'],
	N: ['Nelke', 'Narzisse', 'Nektarine', 'Nachtkerze'],
	O: ['Olive', 'Orchidee', 'Oleander', 'Oregano', 'Orange'],
	P: ['Pappel', 'Petersilie', 'Pfingstrose', 'Primel', 'Pinie', 'Paprika', 'Pflaume'],
	Q: ['Quitte', 'Quecke', 'Quendel'],
	R: ['Rose', 'Rosmarin', 'Rhabarber', 'Rittersporn', 'Raps'],
	S: ['Salbei', 'Sonnenblume', 'Schilf', 'Seerose', 'Spargel', 'Stechpalme', 'Sanddorn'],
	T: ['Tanne', 'Tulpe', 'Thymian', 'Tomate', 'Trollblume'],
	U: ['Ulme', 'Usambaraveilchen'],
	V: ['Veilchen', 'Vergissmeinnicht', 'Vanille', 'Vogelbeere'],
	W: ['Weide', 'Walnuss', 'Wacholder', 'Wicke', 'Waldmeister', 'Weinrebe'],
	Y: ['Yucca', 'Ysop'],
	Z: ['Zeder', 'Zypresse', 'Zitrone', 'Zucchini', 'Zimt', 'Zinnie']
};

const normName = (name: string) => name.trim().replace(/\s+/g, ' ').toLowerCase();
// "Ö" → "O", "ß"/Ziffern → keiner
const initial = (word: string) => word.normalize('NFD')[0]?.toUpperCase() ?? '';
const pick = (lists: Record<string, string[]>, letter: string, n: number) => {
	const list = lists[letter] ?? Object.values(lists).flat();
	return list[n % list.length];
};

/**
 * "Anna Maria Müller" → "Amsel Mangold": Tier zum ersten, Pflanze zum letzten Wort, ausgewählt per
 * HMAC des Namens (ohne den Schlüssel nicht umkehrbar). `attempt` liefert weitere Kandidaten mit
 * denselben Anfangsbuchstaben; eindeutig macht es erst aliasesFor().
 */
export function pseudonym(name: string, key: string, attempt = 0): string {
	const norm = normName(name);
	if (!norm) return '';
	const words = norm.split(' ');
	const hash = createHmac('sha256', key)
		.update(attempt ? `${norm}\u0000${attempt}` : norm)
		.digest();
	return `${pick(ANIMALS, initial(words[0]), hash.readUInt16BE(0))} ${pick(PLANTS, initial(words.at(-1)!), hash.readUInt16BE(2))}`;
}

/** Name → Pseudonym; `text` ersetzt bekannte Namen in freiem Text (Titel, Notizen), `restore` macht das rückgängig. */
export interface Alias {
	(name: string): string;
	text: (text: string) => string;
	restore: (text: string) => string;
}

// Namensteile, die auch gewöhnliche Wörter sind ("Abholung von Gästen").
const PARTICLES = new Set([
	'von',
	'vom',
	'van',
	'der',
	'den',
	'de',
	'zu',
	'zum',
	'la',
	'le',
	'di',
	'da',
	'du',
	'del',
	'dos',
	'ten',
	'ter'
]);
// Ein einzelner Vor- oder Nachname, der zu mehreren Personen passt.
export const AMBIGUOUS = '[Name]';
const escapeRe = (s: string) => s.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');

/**
 * Pseudonyme für die Namen eines Jahrgangs (nach id sortiert): Ist ein Pseudonym schon vergeben,
 * bekommt der jüngere Name den nächsten freien Kandidaten mit denselben Anfangsbuchstaben; erst wenn
 * alle vergeben sind (bei "U. U." gibt es nur vier), eine Nummer. Gleiche Namen bleiben gleich (in
 * Team-Listen stehen nur Namen). Namen außerhalb (Slack-Konten) reihen sich genauso ein.
 */
export function aliasesFor(names: string[], key: string): Alias {
	const byName = new Map<string, string>();
	const taken = new Set<string>();
	// Pseudonym (klein) → Name, wie er gespeichert ist
	const real = new Map<string, string>();
	const alias = ((name: string) => {
		const norm = normName(name);
		if (!norm) return '';
		let out = byName.get(norm);
		if (!out) {
			out = pseudonym(norm, key);
			for (let i = 1; i < 50 && taken.has(out); i++) out = pseudonym(norm, key, i);
			if (taken.has(out)) {
				let n = 2;
				while (taken.has(`${out} ${n}`)) n++;
				out = `${out} ${n}`;
			}
			taken.add(out);
			byName.set(norm, out);
			real.set(normName(out), name.trim());
		}
		return out;
	}) as Alias;
	names.forEach(alias);

	// Freier Text: ganze Namen, dazu jeder einzelne Namensteil (auch die Hälften von "Anna-Lena")
	// ab zwei Buchstaben; passt einer zu mehreren Personen, wird er zu [Name].
	// ponytail: findet nur Namen aus dem Jahrgang, keine Fremden ("Frau Schmidt") und keine Spitznamen.
	const parts = new Map<string, string>();
	for (const norm of byName.keys()) {
		for (const part of new Set(norm.split(/[\s-]+/).concat(norm.split(' '))))
			if ([...part].length >= 2 && !PARTICLES.has(part))
				parts.set(
					part,
					parts.has(part) && parts.get(part) !== byName.get(norm) ? AMBIGUOUS : byName.get(norm)!
				);
	}
	for (const [norm, out] of byName) parts.set(norm, out);
	const anyOf = (words: Iterable<string>) => {
		const tokens = [...words].sort((a, b) => b.length - a.length).map(escapeRe);
		return tokens.length
			? new RegExp(
					`(?<![\\p{L}\\p{N}])(${tokens.map((t) => t.replace(/ /g, '\\s+')).join('|')})(?![\\p{L}\\p{N}])`,
					'giu'
				)
			: null;
	};
	const re = anyOf(parts.keys());
	alias.text = (text) => (re ? text.replace(re, (m) => parts.get(normName(m)) ?? AMBIGUOUS) : text);
	const back = anyOf(real.keys());
	alias.restore = (text) => (back ? text.replace(back, (m) => real.get(normName(m)) ?? m) : text);
	return alias;
}

// Namenslisten an Programmpunkten (Team-Info, Fahrer*innen, Verantwortliche)
const NAME_ARRAYS = new Set(['team', 'drivers', 'responsible']);
// In JSON-Feldern (Lagebild, Shuttle-Personen …): diese Schlüssel sind Personendaten.
const JSON_REDACT = new Set([
	'email',
	'departedBy',
	'arrivedBy',
	'updatedBy',
	'mutedBy',
	'slackId',
	'plate'
]);

/**
 * Schwärzt ein JSON-Feld: Schlüssel aus JSON_REDACT; `name` und `text` an Objekten mit `personId`
 * bzw. `name` in Personenlisten (`maskNames`) werden zum Pseudonym; ein `text` neben `parts` (Warnungen)
 * wird aus den Teilen neu gebildet.
 */
export function redactJson(value: unknown, alias: Alias, maskNames = false): unknown {
	if (Array.isArray(value)) return value.map((v) => redactJson(v, alias, maskNames));
	if (typeof value === 'string') return alias.text(value);
	if (!value || typeof value !== 'object') return value;
	const out: Record<string, unknown> = {};
	const person = 'personId' in value || maskNames;
	for (const [k, v] of Object.entries(value)) {
		if (JSON_REDACT.has(k)) out[k] = v == null ? v : REDACTED;
		else if (NAME_ARRAYS.has(k) && Array.isArray(v))
			out[k] = v.map((n) => (typeof n === 'string' ? alias(n) : n));
		else if (
			person &&
			(k === 'name' || (k === 'text' && !('parts' in value))) &&
			typeof v === 'string'
		)
			out[k] = alias(v);
		else if (typeof v === 'string') out[k] = alias.text(v);
		else out[k] = redactJson(v, alias, k === 'people');
	}
	if (Array.isArray(out.parts) && typeof out.text === 'string')
		out.text = (out.parts as unknown[])
			.map((p) => (typeof p === 'string' ? p : ((p as { text?: string })?.text ?? '')))
			.join('');
	return out;
}

// Personenlisten in JSON-Feldern, deren `name` ohne personId daneben steht.
const NAME_LISTS = new Set(['Query.shuttlePeople']);

function redactValue(cls: FieldClass, value: unknown, key: string, alias: Alias): unknown {
	if (value == null) return value;
	// Sichtbarer Text kann trotzdem Namen enthalten ("Abholung Bruno"): die werden ersetzt.
	if (cls === 'visible')
		return typeof value === 'string'
			? alias.text(value)
			: Array.isArray(value)
				? value.map((v) => (typeof v === 'string' ? alias.text(v) : v))
				: value;
	if (cls === 'redact')
		return Array.isArray(value) ? value.map((v) => (v == null ? v : REDACTED)) : REDACTED;
	if (cls === 'name')
		return Array.isArray(value)
			? value.map((v) => (typeof v === 'string' ? alias(v) : v))
			: typeof value === 'string'
				? alias(value)
				: REDACTED;
	return redactJson(value, alias, NAME_LISTS.has(key));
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

// `sets`: alle Auswahlen dieses Objekts. Dasselbe Feld darf mehrfach dastehen (auch über Fragmente), GraphQL
// legt die Teile zusammen; deshalb wird je Antwort-Schlüssel einmal geschwärzt, mit allen Teilen. `out`
// fängt leer an: was hier keiner Auswahl zugeordnet wird, geht nicht hinaus.
function redactObject(
	schema: GraphQLSchema,
	type: GraphQLObjectType,
	sets: SelectionSetNode[],
	data: Record<string, unknown>,
	fragments: Fragments,
	alias: Alias
): Record<string, unknown> {
	const out: Record<string, unknown> = {};
	const byKey = new Map<string, FieldNode[]>();
	for (const node of sets.flatMap((s) => fieldsOf(s, fragments))) {
		const key = node.alias?.value ?? node.name.value;
		byKey.set(key, [...(byKey.get(key) ?? []), node]);
	}
	for (const [key, nodes] of byKey) {
		const [node] = nodes;
		if (!(key in data)) continue;
		// __typename, __schema, __type: das Schema, keine Daten
		if (node.name.value.startsWith('__')) out[key] = data[key];
		const field = type.getFields()[node.name.value];
		if (!field) continue;
		const named = getNamedType(field.type);
		const value = data[key];
		if (isObjectType(named)) {
			const inner = nodes.flatMap((n) => n.selectionSet ?? []);
			const sub = (v: unknown) =>
				v && typeof v === 'object'
					? redactObject(schema, named, inner, v as Record<string, unknown>, fragments, alias)
					: v;
			out[key] = Array.isArray(value) ? value.map(sub) : sub(value);
		} else {
			out[key] = redactValue(
				classify(type.name, field.name, named.name),
				value,
				`${type.name}.${field.name}`,
				alias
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
	data: Record<string, unknown>,
	alias: Alias
) {
	const root =
		operation.operation === 'mutation' ? schema.getMutationType() : schema.getQueryType();
	return root ? redactObject(schema, root, [operation.selectionSet], data, fragments, alias) : {};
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
	// Titel, Notizen und Adressen enthalten Namen („Abholung Bruno“)
	'title',
	'timeNote',
	'address',
	'label',
	'personName',
	'nameSlack',
	'messageHead',
	'messageBody',
	'plan',
	'plate'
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
