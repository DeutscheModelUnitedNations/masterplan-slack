<!-- Papierkorb einer Art (Programmpunkte, Personen, Orte, Gruppen): was in den letzten 30 Tagen im
     Jahrgang gelöscht wurde, mit „Wiederherstellen“. Lädt beim Aufklappen. -->
<script lang="ts">
	import { toast } from 'svelte-sonner';
	import { ask, change } from '#lib/api/raw.ts';
	import { errorMessage } from '#lib/api/call.ts';
	import Menu from './Menu.svelte';

	let {
		kind,
		eventId,
		onRestored
	}: {
		kind: 'item' | 'person' | 'location' | 'group';
		eventId: number;
		onRestored?: () => void;
	} = $props();

	type Entry = {
		id: number;
		kind: string;
		label: string;
		deletedBy: string | null;
		deletedAt: string | Date;
	};
	let entries = $state<Entry[] | null>(null);

	async function load() {
		try {
			entries = (await ask<Entry[]>('trash', { eventId })).filter((e) => e.kind === kind);
		} catch (e) {
			entries = [];
			toast.error(errorMessage(e));
		}
	}

	async function restore(entry: Entry) {
		try {
			await change('restoreFromTrash', { id: entry.id, eventId });
			toast.success(`„${entry.label}“ wiederhergestellt.`);
			entries = entries?.filter((e) => e.id !== entry.id) ?? null;
			onRestored?.();
		} catch (e) {
			toast.error(errorMessage(e));
		}
	}

	const when = (at: string | Date) =>
		new Date(at).toLocaleString('de-DE', {
			day: '2-digit',
			month: '2-digit',
			hour: '2-digit',
			minute: '2-digit'
		});
</script>

<Menu label="Papierkorb" onopen={load}>
	{#snippet trigger()}
		<i class="fa-solid fa-trash-can-undo" aria-hidden="true"></i> Papierkorb
	{/snippet}
	{#if !entries}
		<li class="px-3 py-1.5"><span class="loading loading-spinner loading-xs"></span></li>
	{:else if !entries.length}
		<li class="text-base-content/70 px-3 py-1.5 text-sm">
			Nichts gelöscht in den letzten 30 Tagen.
		</li>
	{:else}
		{#each entries as entry (entry.id)}
			<li class="border-base-300/70 border-b last:border-0">
				<div class="flex flex-col items-start gap-1 px-3 py-2">
					<span class="font-medium">{entry.label}</span>
					<span class="text-base-content/70 text-xs">
						Gelöscht {when(entry.deletedAt)}{entry.deletedBy ? `, ${entry.deletedBy}` : ''}
					</span>
					<button class="btn btn-xs btn-outline" onclick={() => restore(entry)}>
						Wiederherstellen
					</button>
				</div>
			</li>
		{/each}
	{/if}
</Menu>
