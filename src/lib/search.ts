// Suche über alles (Strg + K): reine Funktionen, geprüft von scripts/check-search.ts.
export type HitKind = 'person' | 'group' | 'place' | 'vehicle' | 'item';
export interface Entry {
	kind: HitKind;
	id: number;
	name: string;
	// zweite Zeile
	note: string;
	// weitere Wörter, unter denen es gefunden wird
	more?: string;
	href: string;
	// statt des Symbols der Trefferart
	icon?: string;
	color?: string;
}

// Ohne Akzente und Umlautpunkte: „larche“ findet „Lärche“
export const plain = (s: string) => s.normalize('NFD').replace(/\p{M}/gu, '').toLowerCase();

// Jedes Wort muss vorkommen, im Namen oder daneben („spülen samstag“). Namen, die so anfangen, zuerst;
// sonst bleibt die Reihenfolge.
export function search(entries: Entry[], query: string): Entry[] {
	const words = plain(query).split(/\s+/).filter(Boolean);
	if (!words.length) return [];
	const rank = (name: string) =>
		name.startsWith(words[0])
			? 0
			: name.includes(` ${words[0]}`)
				? 1
				: name.includes(words[0])
					? 2
					: 3;
	return entries
		.flatMap((e) => {
			const name = plain(e.name);
			const all = `${name} ${plain(e.note)} ${plain(e.more ?? '')}`;
			return words.every((w) => all.includes(w)) ? [{ e, r: rank(name) }] : [];
		})
		.sort((a, b) => a.r - b.r)
		.map((x) => x.e);
}
