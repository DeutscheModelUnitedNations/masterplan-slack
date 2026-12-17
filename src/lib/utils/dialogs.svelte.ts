// Rückfragen in der App statt confirm() des Browsers, wie in DELEGATOR:
//   if (!(await confirmDialog({ title: '„X“ löschen?', confirmLabel: 'Löschen', danger: true }))) return;
// DialogHost.svelte im Layout zeigt die gerade offene. Für Meldungen gibt es `toast` (svelte-sonner).
interface Options {
	title: string;
	text?: string;
	confirmLabel: string;
	cancelLabel?: string;
	// Roter Knopf für alles, was sich nicht zurücknehmen lässt
	danger?: boolean;
}

let current = $state.raw<(Options & { resolve: (ok: boolean) => void }) | null>(null);

export const dialogs = {
	get current() {
		return current;
	},
	answer(ok: boolean) {
		const open = current;
		current = null;
		open?.resolve(ok);
	}
};

// Eine neue Rückfrage bricht eine noch offene ab.
export function confirmDialog(options: Options): Promise<boolean> {
	dialogs.answer(false);
	return new Promise((resolve) => (current = { ...options, resolve }));
}
