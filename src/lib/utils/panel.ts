import { confirmDialog } from './dialogs.svelte';

// Es ist immer höchstens ein Seitenpanel offen (SidePanel.svelte meldet sich hier an). Wer ein anderes
// öffnet oder die Grundlage wechselt (Tag, Veranstaltung), fragt vorher `await leavePanel()`.
let current: { dirty: () => boolean; close: () => void } | null = null;

export function registerPanel(panel: NonNullable<typeof current>): () => void {
	current = panel;
	return () => {
		if (current === panel) current = null;
	};
}

export const panelDirty = () => current?.dirty() ?? false;

export async function mayLeavePanel(): Promise<boolean> {
	return (
		!panelDirty() ||
		confirmDialog({
			title: 'Ungespeicherte Änderungen verwerfen?',
			confirmLabel: 'Verwerfen',
			cancelLabel: 'Weiter bearbeiten',
			danger: true
		})
	);
}

export function closePanel() {
	const panel = current;
	current = null;
	panel?.close();
}

// Schließt das offene Panel; bei ungespeicherten Änderungen nur nach Rückfrage. false = bleibt offen.
export async function leavePanel(): Promise<boolean> {
	if (!(await mayLeavePanel())) return false;
	closePanel();
	return true;
}
