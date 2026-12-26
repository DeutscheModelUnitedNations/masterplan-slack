// Selbsttest der Schwärzung für KI-Assistenten: node --experimental-strip-types scripts/check-redact.ts
import assert from 'node:assert/strict';
import { buildSchema, parse, type OperationDefinitionNode } from 'graphql';
import {
	forbiddenFilter,
	fragmentsOf,
	aliasesFor,
	pseudonym,
	REDACTED,
	redactJson,
	redactResult
} from '../src/api/mcp/redact.ts';

const KEY = 'check-key';
const P = aliasesFor([], KEY);
assert.match(pseudonym('Anna Maria Müller', KEY), /^A\S+ M\S+$/, 'Initialen bleiben');
assert.match(pseudonym('Ömer Özdemir', KEY), /^O\S+ O\S+$/, 'Umlaute zählen als Grundbuchstabe');
assert.match(pseudonym('Xaver Xu', KEY), /^Xerus \S+$/, 'fehlende Pflanze: irgendeine');
assert.equal(pseudonym('  anna   maria MÜLLER ', KEY), pseudonym('Anna Maria Müller', KEY));
assert.equal(pseudonym('  ', KEY), '');
// Zwei verschiedene Namen mit gleichem Pseudonym: der zuerst angelegte behält es, der andere bekommt
// ein anderes mit denselben Anfangsbuchstaben.
const names = Array.from({ length: 400 }, (_, i) => `Anna Test${i} Müller`);
const base = new Map<string, string>();
const [a, b] = names.flatMap((n) => {
	const p = pseudonym(n, KEY);
	if (base.has(p)) return [base.get(p)!, n];
	base.set(p, n);
	return [];
});
const ab = aliasesFor([a, b, a], KEY);
assert.equal(ab(a), pseudonym(a, KEY));
assert.notEqual(ab(b), ab(a));
assert.match(ab(b), /^A\S+ M\S+$/, 'ohne Nummer, gleiche Initialen');
assert.notEqual(aliasesFor([b, a], KEY)(a), pseudonym(a, KEY), 'Reihenfolge = id');
// Erst wenn alle Paare vergeben sind, eine Nummer ("Uhu"/"Unke" × "Ulme"/"Usambaraveilchen").
const uu = Array.from({ length: 6 }, (_, i) => `Udo${i} Ufer`);
const uuAlias = aliasesFor(uu, KEY);
assert.equal(new Set(uu.map(uuAlias)).size, 6);
assert.equal(uu.map(uuAlias).filter((s) => /\d$/.test(s)).length, 2, 'vier Paare, dann Nummern');

// Namen in freiem Text
const team = aliasesFor(['Bruno Birke', 'Anna-Lena von Berg', 'Anna Müller', 'Max Muster'], KEY);
assert.equal(
	team.text('Abholung Bruno am Bahnhof, dann bruno  birke und Birkes Koffer'),
	`Abholung ${team('Bruno Birke')} am Bahnhof, dann ${team('Bruno Birke')} und Birkes Koffer`,
	'Vorname, ganzer Name (Groß/klein, Leerzeichen), kein Treffer mitten im Wort'
);
assert.equal(
	team.text('Anna holt Lena ab'),
	`[Name] holt ${team('Anna-Lena von Berg')} ab`,
	'mehrdeutig'
);
assert.equal(
	team.text('Fahrt von Max zum Bus'),
	`Fahrt von ${team('Max Muster')} zum Bus`,
	'von bleibt'
);
assert.equal(aliasesFor([], KEY).text('Abholung Bruno'), 'Abholung Bruno');
// Zurückschreiben: Pseudonyme werden wieder zu Namen, auch mit Nummer („Uhu Ulme 2“)
assert.equal(
	team.restore(
		`Abholung ${team('Bruno Birke')} am Gleis, mit ${team('Anna Müller').toUpperCase()}`
	),
	'Abholung Bruno Birke am Gleis, mit Anna Müller'
);
assert.deepEqual(
	uu.map((n) => uuAlias.restore(`x ${uuAlias(n)} y`)),
	uu.map((n) => `x ${n} y`)
);
assert.equal(team.restore('Ein Adler im Wald'), 'Ein Adler im Wald');

const schema = buildSchema(`
	scalar JSON
	type People { id: Int name: String email: String presences: JSON slackId: ID friend: People }
	type Scheduleitems { id: Int title: String departedBy: String people(where: JSON, orderBy: JSON): [People] }
	type Query { people(where: JSON): [People] items: [Scheduleitems] globalAdmins: [String] lagebild: JSON shuttlePeople: JSON secret: String }
`);
const run = (source: string, data: Record<string, unknown>) => {
	const doc = parse(source);
	const op = doc.definitions.find(
		(d) => d.kind === 'OperationDefinition'
	) as OperationDefinitionNode;
	return redactResult(schema, op, fragmentsOf(doc), data, P);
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
			{
				id: 1,
				name: P('Anna Maria Müller'),
				mail: REDACTED,
				presences: { 3: [{ from: 'a', to: 'b' }] }
			}
		],
		items: [
			{ title: 'Abholung', departedBy: REDACTED, people: [{ name: P('Ben Bauer'), email: null }] }
		],
		globalAdmins: [REDACTED],
		secret: REDACTED
	},
	'Aliase, Fragmente, Listen, null bleibt null, unbekannte Textfelder geschwärzt'
);

// Dasselbe Feld mehrfach (direkt, über Fragmente): jede Auswahl wird geschwärzt, keine überschreibt die andere
const twice = run(
	`{ people { name } people { email friend { email } } ...Q p2: people { id } }
	fragment Q on Query { people { id slackId friend { name } } }`,
	{
		people: [
			{
				id: 1,
				name: 'Anna Müller',
				email: 'a@x.de',
				slackId: 'U123',
				friend: { name: 'Ben Bauer', email: 'b@x.de' }
			}
		],
		p2: [{ id: 1 }],
		extra: 'nicht ausgewählt'
	}
);
assert.deepEqual(
	twice,
	{
		people: [
			{
				id: 1,
				name: P('Anna Müller'),
				email: REDACTED,
				slackId: REDACTED,
				friend: { name: P('Ben Bauer'), email: REDACTED }
			}
		],
		p2: [{ id: 1 }]
	},
	'mehrfach ausgewählt: alles geschwärzt, Slack-ID (Typ ID) auch, Unbekanntes fehlt'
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
assert.equal(w.text, `${P('Anna Müller')}: abwesend bei „X“.`, 'Warnungstext aus den Teilen');
assert.equal(w.parts[0].text, P('Anna Müller'));
assert.equal(w.parts[2].text, '„X“', 'Teile ohne Person bleiben');
assert.equal(w.key, 'absent:5:9');
assert.equal(lage.lagebild.shuttles[0].departedBy, REDACTED);
assert.deepEqual(
	[lage.lagebild.shuttles[0].team, lage.lagebild.shuttles[0].drivers],
	[[P('Ben Bauer')], [P('Cem Celik')]]
);
assert.equal(lage.shuttlePeople[0].name, P('Anna Müller'));
assert.equal(JSON.stringify(lage).includes('Anna'), false, 'auch kein Vorname');
assert.equal(JSON.stringify(lage).includes('Müller'), false);
assert.equal(
	JSON.stringify(redactJson({ email: 'x@y.de' }, P)),
	JSON.stringify({ email: REDACTED })
);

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
assert.ok(
	filter(`{ people { id } items { people(where: { title: { ilike: "%Anna%" } }) { id } } }`),
	'Titel enthalten Namen'
);
assert.equal(filter(`{ people(where: { id: { eq: 1 } }) { id } }`), undefined);

console.log('redact ok');
