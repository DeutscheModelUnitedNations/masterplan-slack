// Das Handbuch unter /hilfe: Reihenfolge der Seiten und welche Ansicht auf welche Seite verweist.
// Der Text steht in docs/handbuch/<seite>.md (erste Zeile „# Titel“), die Bilder erzeugt
// scripts/docs-screenshots.ts. Ohne App-Importe, damit die Skripte die Datei auch lesen können.
import type { View } from './types';

export const HANDBUCH: { title: string; pages: string[] }[] = [
	{ title: 'Erste Schritte', pages: ['einstieg', 'mein-plan', 'rollen'] },
	{
		title: 'Planung',
		pages: ['ablaufplan', 'lagebild', 'fahrzeuge', 'personen', 'gruppen', 'orte', 'getraenkeliste']
	},
	{ title: 'Versand', pages: ['slack-versand', 'fahrt-nachrichten', 'veranstaltungen'] },
	{ title: 'Mehr', pages: ['import-export', 'drucken', 'papierkorb', 'ki-assistenten', 'faq'] }
];

export const HANDBUCH_PAGES = HANDBUCH.flatMap((g) => g.pages);

/** Seite, auf die „Mehr im Handbuch“ in der Kurzhilfe einer Ansicht zeigt */
export const VIEW_PAGE: Record<View, string> = {
	plan: 'mein-plan',
	'meine-getraenke': 'getraenkeliste',
	ablauf: 'ablaufplan',
	lage: 'lagebild',
	personen: 'personen',
	gruppen: 'gruppen',
	orte: 'orte',
	getraenke: 'getraenkeliste',
	versand: 'slack-versand',
	daten: 'veranstaltungen',
	rollen: 'rollen',
	'ki-zugang': 'ki-assistenten'
};

export const SHOT_THEMES = ['light', 'dark'] as const;

/** `![…](shot:<id>)` im Text; die Datei erzeugt `bun run docs:screenshots` */
export const shotPath = (theme: string, id: string) => `/handbuch/${theme}/${id}.jpg`;

/** Alle `shot:`-Bezüge eines Seitentexts */
export const shotIds = (markdown: string) =>
	[...markdown.matchAll(/\]\(shot:([\w/-]+)\)/g)].map((m) => m[1]);
