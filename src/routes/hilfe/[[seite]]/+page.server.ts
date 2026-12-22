// Handbuch: rendert docs/handbuch/<seite>.md. Öffentlich (hooks.server.ts), zeigt nur Demo-Daten.
import { error, redirect } from '@sveltejs/kit';
import { Marked } from 'marked';
import { HANDBUCH, HANDBUCH_PAGES, SHOT_THEMES, shotPath } from '#lib/handbuch.ts';

const sources = import.meta.glob<string>('/docs/handbuch/*.md', {
	query: '?raw',
	import: 'default',
	eager: true
});
const source = (page: string) => sources[`/docs/handbuch/${page}.md`];
const titleOf = (md: string) => /^# (.+)$/m.exec(md)?.[1] ?? '';

const escape = (s: string) =>
	s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;');
const slug = (s: string) =>
	s
		.toLowerCase()
		.replace(/[^\p{L}\p{N}]+/gu, '-')
		.replace(/^-|-$/g, '');

function render(md: string) {
	const toc: { id: string; text: string }[] = [];
	const marked = new Marked({
		renderer: {
			heading({ tokens, depth, text }) {
				if (depth === 1) return '';
				// „## Titel {#anker}“ setzt den Anker selbst
				const [, title, explicit] = /^(.*?)(?:\s*\{#([\w-]+)\})?$/.exec(text)!;
				const inner = this.parser.parseInline(tokens).replace(/\s*\{#[\w-]+\}$/, '');
				const id = explicit ?? slug(title);
				text = title;
				if (depth === 2) toc.push({ id, text: text.replace(/[*_`]/g, '') });
				return `<h${depth} id="${id}">${inner}</h${depth}>`;
			},
			// Ein Bild je Design; CSS zeigt das zum gewählten Design passende
			image({ href, text }) {
				if (!href.startsWith('shot:')) return `<img src="${escape(href)}" alt="${escape(text)}">`;
				const id = href.slice(5);
				return SHOT_THEMES.map(
					(t) =>
						// Verkleinert, ein Klick zeigt das Bild in voller Größe
						`<a class="shot shot-${t}" href="${shotPath(t, id)}" target="_blank"><img src="${shotPath(t, id)}" alt="${escape(text)}" loading="lazy"></a>`
				).join('');
			}
		}
	});
	return { html: marked.parse(md, { async: false }), toc };
}

export const load = ({ params }) => {
	if (!params.seite) redirect(307, `/hilfe/${HANDBUCH_PAGES[0]}`);
	const md = source(params.seite);
	if (!md) error(404, 'Diese Handbuch-Seite gibt es nicht.');
	const i = HANDBUCH_PAGES.indexOf(params.seite);
	const link = (page?: string) => (page ? { page, title: titleOf(source(page)) } : undefined);
	return {
		seite: params.seite,
		title: titleOf(md),
		...render(md),
		nav: HANDBUCH.map((g) => ({ title: g.title, pages: g.pages.map((p) => link(p)!) })),
		prev: link(HANDBUCH_PAGES[i - 1]),
		next: link(HANDBUCH_PAGES[i + 1])
	};
};
