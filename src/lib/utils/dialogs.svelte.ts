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
	// Für Folgenschweres: Erst wenn genau das eingetippt oder eingefügt ist, geht der Knopf
	mustType?: string;
	// Dritter Knopf (nur choiceDialog), z. B. „Nur diese“
	altLabel?: string;
}

let current = $state.raw<(Options & { resolve: (ok: boolean | 'alt') => void }) | null>(null);

export const dialogs = {
	get current() {
		return current;
	},
	answer(ok: boolean | 'alt') {
		const open = current;
		current = null;
		open?.resolve(ok);
	}
};

// Eine neue Rückfrage bricht eine noch offene ab.
export function confirmDialog(options: Omit<Options, 'altLabel'>): Promise<boolean> {
	dialogs.answer(false);
	return new Promise(
		(resolve) => (current = { ...options, resolve: (ok) => resolve(ok === true) })
	);
}

// Wie confirmDialog, mit drittem Knopf: true = confirmLabel, 'alt' = altLabel, false = abgebrochen.
export function choiceDialog(options: Options & { altLabel: string }): Promise<boolean | 'alt'> {
	dialogs.answer(false);
	return new Promise((resolve) => (current = { ...options, resolve }));
}
