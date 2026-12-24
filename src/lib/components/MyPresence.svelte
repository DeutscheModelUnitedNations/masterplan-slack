<!-- „Mein Plan“: die eigene Anwesenheit im Seitenpanel (open() vom Seitenkopf aus), davor die Bitte, sie einzutragen. -->
<script lang="ts">
	import { change } from '#lib/api/raw.ts';
	import { act } from '#lib/api/call.ts';
	import { fromRow, rowError, toRow, type Presence, type PresenceRow } from '#lib/presence.ts';
	import { leavePanel } from '#lib/utils/panel.ts';
	import PresenceEditor from './PresenceEditor.svelte';
	import SidePanel from './SidePanel.svelte';

	let {
		personId,
		eventId,
		presences,
		ask,
		onChange
	}: {
		personId: number;
		eventId: number;
		presences: Presence[];
		/** Nachfragen, solange nichts eingetragen ist (nicht mehr nach der Veranstaltung) */
		ask: boolean;
		onChange: () => void;
	} = $props();

	// „Ohne Eintrag“ heißt schon „immer da“, deshalb merkt sich nur der Browser, dass die Frage beantwortet ist.
	const key = $derived(`immer-da-${eventId}-${personId}`);
	let allTime = $derived(localStorage.getItem(key) === '1');
	function confirmAllTime() {
		localStorage.setItem(key, '1');
		allTime = true;
	}

	let rows = $state<PresenceRow[] | null>(null);
	let clean = $state('');
	let saving = $state(false);

	export async function open() {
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
		if (!rows.length) confirmAllTime();
		rows = null;
		onChange();
	}
</script>

{#if ask && !presences.length && !allTime}
	<div class="bg-base-200 flex w-fit flex-wrap items-center gap-3 px-4 py-2.5 text-sm">
		<span>Wann bist du da? Ohne Angabe plant das Orga-Team dich für die ganze Zeit ein.</span>
		<button class="btn btn-outline btn-sm" onclick={open}>Anwesenheit eintragen</button>
		<button class="btn btn-ghost btn-sm" onclick={confirmAllTime}>Ich bin die ganze Zeit da</button>
	</div>
{/if}

{#if rows}
	<SidePanel
		title="Meine Anwesenheit"
		dirty={!saving && JSON.stringify(rows) !== clean}
		onClose={() => (rows = null)}
	>
		<p class="text-sm">
			Wann bist du da? Das Orga-Team sieht das beim Planen sofort. An Programmpunkten, für die du
			schon eingeteilt bist, ändert sich nichts.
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
