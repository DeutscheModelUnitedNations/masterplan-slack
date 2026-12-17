// Es ist immer höchstens ein Seitenpanel offen (SidePanel.svelte meldet sich hier an). Wer ein anderes
// öffnet oder die Grundlage wechselt (Tag, Veranstaltung), fragt vorher `leavePanel()`.
let current: { dirty: () => boolean; close: () => void } | null = null;

export function registerPanel(panel: NonNullable<typeof current>): () => void {
	current = panel;
	return () => {
		if (current === panel) current = null;
	};
}

// Schließt das offene Panel; bei ungespeicherten Änderungen nur nach Rückfrage. false = bleibt offen.
export function leavePanel(): boolean {
	if (!current) return true;
	if (current.dirty() && !confirm('Ungespeicherte Änderungen verwerfen?')) return false;
	const { close } = current;
	current = null;
	close();
	return true;
}
