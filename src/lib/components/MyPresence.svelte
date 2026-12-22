<!-- „Mein Plan“: die eigene Anwesenheit sehen und selbst ändern. -->
<script lang="ts">
	import { change } from '#lib/api/raw.ts';
	import { act } from '#lib/api/call.ts';
	import {
		fromRow,
		presencesLabel,
		rowError,
		toRow,
		type Presence,
		type PresenceRow
	} from '#lib/presence.ts';
	import { leavePanel } from '#lib/utils/panel.ts';
	import PresenceEditor from './PresenceEditor.svelte';
	import SidePanel from './SidePanel.svelte';

	let {
		personId,
		eventId,
		presences,
		onChange
	}: { personId: number; eventId: number; presences: Presence[]; onChange: () => void } = $props();

	let rows = $state<PresenceRow[] | null>(null);
	let clean = $state('');
	let saving = $state(false);

	async function open() {
		if (!(await leavePanel())) return;
		rows = presences.map(toRow);
		clean = JSON.stringify(rows);
	}
	async function save() {
		if (!rows) return;
		saving = true;
		const ok = await act(() =>
			change('setPresences', { personIds: [personId], eventId, presences: rows!.map(fromRow) })
		);
		saving = false;
		if (!ok) return;
		rows = null;
		onChange();
	}
</script>

<p class="flex flex-wrap items-center gap-x-3 gap-y-1 text-sm">
	<span>
		<strong>Anwesenheit:</strong>
		{presences.length ? presencesLabel(presences) : 'die ganze Zeit'}
	</span>
	<button class="btn btn-outline btn-xs" onclick={open}>Ändern</button>
</p>

{#if rows}
	<SidePanel
		title="Meine Anwesenheit"
		dirty={!saving && JSON.stringify(rows) !== clean}
		onClose={() => (rows = null)}
	>
		<p class="text-sm">
			Wann bist du da? Das Orga-Team sieht das beim Planen sofort. An Punkten, für die du schon
			eingeteilt bist, ändert sich nichts.
		</p>
		<PresenceEditor bind:rows />
		{#snippet footer()}
			<button class="btn btn-ghost" onclick={leavePanel}>Abbrechen</button>
			<button
				class="btn btn-primary ml-auto"
				onclick={save}
				disabled={saving || rows?.some((r) => rowError(r))}
			>
				Speichern
			</button>
		{/snippet}
	</SidePanel>
{/if}
