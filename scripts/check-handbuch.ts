// Handbuch vollständig: jede Seite im Menü hat einen Text und umgekehrt, jede Ansicht verweist auf eine
// Seite, Links zwischen Seiten stimmen, und jedes `shot:`-Bild gibt es hell und dunkel
// (sonst: bun run docs:screenshots).
import { existsSync, readdirSync, readFileSync } from 'node:fs';
import { HELP } from '../src/lib/help';
import { HANDBUCH_PAGES, SHOT_THEMES, VIEW_PAGE, shotIds, shotPath } from '../src/lib/handbuch';

const DIR = 'docs/handbuch';
const files = readdirSync(DIR).map((f) => f.replace(/\.md$/, ''));
const problems: string[] = [];
const need = (ok: boolean, msg: string) => ok || problems.push(msg);

for (const p of HANDBUCH_PAGES) need(files.includes(p), `${DIR}/${p}.md fehlt`);
for (const f of files) need(HANDBUCH_PAGES.includes(f), `${f}.md steht nicht in HANDBUCH`);
for (const [view, p] of Object.entries(VIEW_PAGE))
	need(HANDBUCH_PAGES.includes(p), `Ansicht ${view} zeigt auf fehlende Seite ${p}`);

for (const f of files) {
	const md = readFileSync(`${DIR}/${f}.md`, 'utf8');
	need(/^# .+/.test(md), `${f}.md beginnt nicht mit „# Titel“`);
	for (const id of shotIds(md))
		for (const t of SHOT_THEMES)
			need(existsSync(`static${shotPath(t, id)}`), `${f}.md: Bild ${t}/${id} fehlt`);
	// Links auf andere Seiten: [Text](seite) oder [Text](seite#abschnitt)
	for (const [, target] of md.matchAll(/\]\(([a-z-]+)(?:#[\w-]*)?\)/g))
		need(HANDBUCH_PAGES.includes(target), `${f}.md: Link auf fehlende Seite ${target}`);
}

// Jeder Schritt eines Rundgangs zeigt auf ein Element, das es gibt
const markup = readdirSync('src/lib/components')
	.map((f) => readFileSync(`src/lib/components/${f}`, 'utf8'))
	.join('\n');
for (const [view, tips] of Object.entries(HELP))
	for (const { at } of tips)
		need(
			!at || new RegExp(`data-tour=("${at}"|\\{[^}]*'${at}')`).test(markup),
			`Rundgang ${view}: data-tour="${at}" fehlt`
		);

if (problems.length) {
	console.log(problems.join('\n'));
	process.exit(1);
}
console.log(`ok   ${files.length} Seiten`);
