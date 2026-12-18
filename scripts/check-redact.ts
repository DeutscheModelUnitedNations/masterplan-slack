// Selbsttest der Schwärzung für KI-Assistenten: node --experimental-strip-types scripts/check-redact.ts
import assert from 'node:assert/strict';
import { buildSchema, parse, type OperationDefinitionNode } from 'graphql';
import {
	forbiddenFilter,
	fragmentsOf,
	maskName,
	REDACTED,
	redactJson,
	redactResult
} from '../src/api/mcp/redact.ts';

assert.equal(maskName('Anna Maria Müller'), 'Anna Maria M.');
assert.equal(maskName('  Ole   Østergaard '), 'Ole Ø.');
assert.equal(maskName('Anna'), 'Anna');
assert.equal(maskName('anna müller'), 'anna M.');

const schema = buildSchema(`
	scalar JSON
	type People { id: Int name: String email: String presences: JSON }
	type Scheduleitems { id: Int title: String departedBy: String people(where: JSON, orderBy: JSON): [People] }
	type Query { people(where: JSON): [People] items: [Scheduleitems] globalAdmins: [String] lagebild: JSON shuttlePeople: JSON secret: String }
`);
const run = (source: string, data: Record<string, unknown>) => {
	const doc = parse(source);
	const op = doc.definitions.find(
		(d) => d.kind === 'OperationDefinition'
	) as OperationDefinitionNode;
	return redactResult(schema, op, fragmentsOf(doc), data);
};

const r = run(
	`{ p: people { id name mail: email presences } items { title departedBy people { ...P } } globalAdmins secret } fragment P on People { name email }`,
	{
		p: [
			{
				id: 1,
				name: 'Anna Maria Müller',
				mail: 'a@x.de',
				presences: { 3: [{ from: 'a', to: 'b' }] }
			}
		],
		items: [
			{ title: 'Abholung', departedBy: 'b@x.de', people: [{ name: 'Ben Bauer', email: null }] }
		],
		globalAdmins: ['root@x.de'],
		secret: 'geheim'
	}
);
assert.deepEqual(
	r,
	{
		p: [
			{ id: 1, name: 'Anna Maria M.', mail: REDACTED, presences: { 3: [{ from: 'a', to: 'b' }] } }
		],
		items: [{ title: 'Abholung', departedBy: REDACTED, people: [{ name: 'Ben B.', email: null }] }],
		globalAdmins: [REDACTED],
		secret: REDACTED
	},
	'Aliase, Fragmente, Listen, null bleibt null, unbekannte Textfelder geschwärzt'
);

const lage = run(`{ lagebild shuttlePeople }`, {
	lagebild: {
		warnings: [
			{
				key: 'absent:5:9',
				personId: 5,
				text: 'Anna Müller: abwesend bei „X“.',
				parts: [
					{ personId: 5, text: 'Anna Müller' },
					': abwesend bei ',
					{ itemId: 9, text: '„X“' },
					'.'
				]
			}
		],
		shuttles: [
			{ id: 9, title: 'Shuttle', departedBy: 'a@x.de', team: ['Ben Bauer'], drivers: ['Cem Celik'] }
		]
	},
	shuttlePeople: [{ id: 5, name: 'Anna Müller', busy: null }]
}) as any;
const w = lage.lagebild.warnings[0];
assert.equal(w.text, 'Anna M.: abwesend bei „X“.', 'Warnungstext aus gekürzten Teilen');
assert.equal(w.parts[0].text, 'Anna M.');
assert.equal(w.parts[2].text, '„X“', 'Teile ohne Person bleiben');
assert.equal(w.key, 'absent:5:9');
assert.equal(lage.lagebild.shuttles[0].departedBy, REDACTED);
assert.deepEqual(
	[lage.lagebild.shuttles[0].team, lage.lagebild.shuttles[0].drivers],
	[['Ben B.'], ['Cem C.']]
);
assert.equal(lage.shuttlePeople[0].name, 'Anna M.');
assert.equal(JSON.stringify(lage).includes('Müller'), false);
assert.equal(JSON.stringify(redactJson({ email: 'x@y.de' })), JSON.stringify({ email: REDACTED }));

const filter = (source: string, variables = {}) => {
	const doc = parse(source);
	return forbiddenFilter(
		doc.definitions[0] as OperationDefinitionNode,
		fragmentsOf(doc),
		variables
	);
};
assert.ok(filter(`{ people(where: { name: { like: "A%" } }) { id } }`), 'Filter nach Name');
assert.ok(
	filter(`query($w: JSON) { items { people(where: $w) { id } } }`, {
		w: { AND: [{ email: { eq: 'x' } }] }
	}),
	'verschachtelt und über Variablen'
);
assert.ok(filter(`{ items { people(orderBy: { name: asc }) { id } } }`), 'Sortieren nach Name');
assert.equal(filter(`{ people(where: { id: { eq: 1 } }) { id } }`), undefined);

console.log('redact ok');
