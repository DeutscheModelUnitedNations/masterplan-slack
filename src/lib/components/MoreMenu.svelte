<!--
	„Mehr“ im Seitenkopf: was man selten braucht (als <li> im Inhalt), damit nur der Hauptknopf auffällt.
	Mit `kind` am Ende der Papierkorb dieser Art: was in den letzten 30 Tagen im Jahrgang gelöscht wurde.
-->
<script lang="ts">
	import { toast } from 'svelte-sonner';
	import { ask, change } from '#lib/api/raw.ts';
	import { errorMessage } from '#lib/api/call.ts';
	import type { Snippet } from 'svelte';
	import { leavePanel } from '#lib/utils/panel.ts';
	import Menu from './Menu.svelte';
	import SidePanel from './SidePanel.svelte';

	let {
		kind,
		eventId,
		onRestored,
		children
	}: {
		// ohne = kein Papierkorb (kein Recht zum Bearbeiten)
		kind?: 'item' | 'person' | 'location' | 'group';
		eventId: number;
		onRestored?: () => void;
		children?: Snippet;
	} = $props();

	type Entry = {
		id: number;
		kind: string;
		label: string;
		deletedBy: string | null;
		deletedAt: string | Date;
	};
	let entries = $state<Entry[] | null>(null);

	let open = $state(false);
	async function show() {
		if (!(await leavePanel())) return;
		entries = null;
		open = true;
		load();
	}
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

<Menu label="Mehr">
	{#snippet trigger()}
		<i class="ph-bold ph-dots-three" aria-hidden="true"></i><span class="max-sm:hidden">Mehr</span>
	{/snippet}
	{@render children?.()}
	{#if kind}<li>
			<button onclick={show}>
				<i class="ph-duotone ph-trash" aria-hidden="true"></i> Papierkorb
			</button>
		</li>{/if}
</Menu>

{#if open}
	<SidePanel title="Papierkorb" onClose={() => (open = false)}>
		<p class="text-base-content/70 text-sm">Gelöschtes bleibt 30 Tage hier.</p>
		{#if !entries}
			<span class="loading loading-spinner loading-sm" aria-label="Lädt"></span>
		{:else if !entries.length}
			<p>Nichts gelöscht in den letzten 30 Tagen.</p>
		{:else}
			<ul>
				{#each entries as entry (entry.id)}
					<li class="border-base-300/70 flex items-center gap-3 border-b py-2.5">
						<span class="flex min-w-0 flex-1 flex-col">
							<span class="font-medium break-words">{entry.label}</span>
							<span class="text-base-content/70 text-xs break-words">
								Gelöscht {when(entry.deletedAt)}{entry.deletedBy ? `, ${entry.deletedBy}` : ''}
							</span>
						</span>
						<button class="btn btn-sm btn-outline" onclick={() => restore(entry)}>
							Wiederherstellen
						</button>
					</li>
				{/each}
			</ul>
		{/if}
	</SidePanel>
{/if}
