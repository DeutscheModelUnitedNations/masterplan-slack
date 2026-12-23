// Suche über alles (Strg + K): reine Funktionen, geprüft von scripts/check-search.ts.
import { fold } from './locations';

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

// Jedes Wort muss vorkommen, im Namen oder daneben („spülen samstag“). Namen, die so anfangen, zuerst;
// sonst bleibt die Reihenfolge.
export function search(entries: Entry[], query: string): Entry[] {
	const words = fold(query).split(/\s+/).filter(Boolean);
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
			const name = fold(e.name);
			const all = `${name} ${fold(e.note)} ${fold(e.more ?? '')}`;
			return words.every((w) => all.includes(w)) ? [{ e, r: rank(name) }] : [];
		})
		.sort((a, b) => a.r - b.r)
		.map((x) => x.e);
}
