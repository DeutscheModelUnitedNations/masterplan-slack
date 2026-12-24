// Teilfahrt geändert: dieselbe Änderung für die anderen Teilfahrten übernehmen? (Zeit: um dieselbe
// Differenz, „Von“ und „Bis“ je für sich.) Fragt nach und liefert, ob übernommen wurde.
import { splitChanges } from '#lib/itemPanel.ts';
import type { ItemState } from '#lib/itemState.ts';
import { confirmDialog } from '#lib/utils/dialogs.svelte.ts';
import { act } from './call';
import { client } from './rumbleClient/client';

export async function offerSync(
	id: number,
	siblings: number,
	was: ItemState,
	now: ItemState
): Promise<boolean> {
	const { fields, labels, shift, endShift } = splitChanges(was, now);
	if (!siblings || !fields.length) return false;
	const ok = await confirmDialog({
		title: `Auch für ${siblings === 1 ? 'die andere Teilfahrt' : `die anderen ${siblings} Teilfahrten`} übernehmen?`,
		text: `Geändert: ${labels.join(', ')}.`,
		confirmLabel: 'Für alle übernehmen',
		cancelLabel: 'Nur diese Fahrt'
	});
	return (
		ok && act(() => client.mutate.syncSplit({ __args: { itemId: id, fields, shift, endShift } }))
	);
}
