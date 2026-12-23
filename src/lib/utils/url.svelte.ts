// Was gerade zu sehen ist, steht in der URL - so funktionieren Teilen, Zurück und Vorwärts:
//   /ansicht ? event=ID & tag=ID & ansicht=kalender & offen=ID (Eintrag im Seitenpanel) & filter=p12.g3
//   Kalender „Nebeneinander“: links gilt filter, rechts der Parameter „rechts“ (auch leer)
// Die URL ist die einzige Quelle: lesen mit `param`/`paramId`, ändern mit `navigate`.
import { untrack } from 'svelte';
import { goto } from '$app/navigation';
import { page } from '$app/state';
import { parseFilter } from '../filter';
import { pickInitialDay } from './dates';

type Patch = Record<string, string | number | null>;

// Schon gewünscht, aber noch nicht in der URL. Mehrere Änderungen auf einmal werden ein Verlaufseintrag.
let pending = $state.raw<Patch>({});
let push = false;
let tail: Promise<void> = Promise.resolve();
let own: string | null = null;
let leaving = false;

export function param(name: string): string | null {
	const value = name in pending ? pending[name] : page.url.searchParams.get(name);
	return value == null ? null : String(value);
}
export const paramId = (name: string): number | null => Number(param(name)) || null;

// Für Links zwischen Ansichten: Veranstaltung und Tag bleiben.
export function carried(): string {
	const keep = new URLSearchParams(
		[...page.url.searchParams].filter(([k]) => k === 'event' || k === 'tag')
	).toString();
	return keep && `?${keep}`;
}

// Parameter setzen (null = entfernen). `replace` für Vorgaben, zu denen „Zurück“ nicht führen soll.
export function navigate(patch: Patch, replace = false): Promise<void> {
	if (leaving) return tail;
	untrack(() => (pending = { ...pending, ...patch }));
	push ||= !replace;
	// Erst im nächsten Task: „altes Panel zu“ und nach `await leavePanel()` „neues auf“ ist ein Schritt.
	return (tail = tail
		.then(() => new Promise((r) => setTimeout(r)))
		.then(flush)
		.catch(() => {}));
}

async function flush() {
	const patch = pending;
	if (!Object.keys(patch).length) return;
	const replace = !push;
	push = false;
	const url = new URL(page.url.href);
	for (const [k, v] of Object.entries(patch))
		v == null ? url.searchParams.delete(k) : url.searchParams.set(k, String(v));
	try {
		own = url.href;
		if (url.href !== page.url.href) await goto(url, { replace, reset: false });
	} finally {
		own = null;
		// Was während des Wechsels dazukam, bleibt stehen.
		pending = Object.fromEntries(
			Object.entries(pending).filter(([k, v]) => !(k in patch) || patch[k] !== v)
		);
	}
}

// Für das Seitenpanel: eigene Änderungen schließen es nicht, Links und Zurück/Vorwärts schon.
export const isOwnNavigation = (url: URL | undefined) => own != null && url?.href === own;
// Beim Schließen wegen Zurück/Vorwärts steht das Ziel fest - dann schreibt niemand in die URL.
export function whileLeaving<T>(fn: () => T): T {
	leaving = true;
	try {
		return fn();
	} finally {
		leaving = false;
	}
}

// Der Filter (?filter, siehe #lib/filter). Kein eigener Verlaufseintrag je Haken.
export const filterKeys = (name = 'filter') => parseFilter(param(name));
export const setFilter = (keys: string[]) => navigate({ filter: keys.join('.') || null }, true);

// Der gewählte Tag (?tag). Fehlt er oder gibt es ihn nicht, gilt heute bzw. der nächste - und steht
// dann auch in der URL, damit ein geteilter Link später denselben Tag zeigt.
export function useDay(days: () => { id: number; date: string | null }[]) {
	const id = $derived(
		(days().find((d) => d.id === paramId('tag')) ?? pickInitialDay(days()))?.id ?? null
	);
	$effect(() => {
		if (id != null && id !== paramId('tag')) navigate({ tag: id }, true);
	});
	return {
		get id() {
			return id;
		}
	};
}

// Öffnet den Eintrag aus ?offen, sobald er geladen ist. `openId` = was gerade offen ist.
export function useOpen<T extends { id: number }>(
	list: () => T[],
	openId: () => number | null | undefined,
	open: (entry: T) => void
) {
	$effect(() => {
		page.url; // auch wenn ?offen gleich bleibt: Zurück hat das Panel geschlossen
		const id = paramId('offen');
		const entry = id == null ? undefined : list().find((x) => x.id === id);
		untrack(() => entry && openId() !== id && open(entry));
	});
}
