<!-- Verlauf eines Eintrags: wer hat wann was geändert. Lädt erst beim Aufklappen. -->
<script lang="ts">
	import { ask } from '$lib/api/raw';
	import { errorMessage } from '$lib/api/call';

	let { kind, id }: { kind: 'item' | 'person' | 'location' | 'group'; id: number } = $props();

	type Entry = { id: number; text: string; by: string | null; at: string | Date };
	let entries = $state<Entry[] | null>(null);
	let failed = $state<string | null>(null);

	async function load() {
		try {
			entries = await ask<Entry[]>('history', { kind, id });
		} catch (e) {
			failed = errorMessage(e);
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

<details
	class="group border-base-300 border-t pt-3 text-sm"
	ontoggle={(e) => e.currentTarget.open && load()}
>
	<summary
		class="text-base-content/70 hover:text-base-content flex w-fit cursor-pointer list-none items-center gap-2 [&::-webkit-details-marker]:hidden"
	>
		<i
			class="fa-solid fa-chevron-right w-2 text-[0.6rem] transition-transform group-open:rotate-90 motion-reduce:transition-none"
			aria-hidden="true"
		></i>
		Verlauf
	</summary>
	{#if failed}
		<p class="text-danger mt-2">{failed}</p>
	{:else if !entries}
		<span class="loading loading-spinner loading-xs mt-2" aria-label="Lädt"></span>
	{:else if !entries.length}
		<p class="text-base-content/70 mt-2">Noch keine Änderungen aufgezeichnet.</p>
	{:else}
		<ol class="mt-2 flex flex-col gap-2">
			{#each entries as entry (entry.id)}
				<li class="border-base-300 border-l-2 pl-3">
					<p>{entry.text}</p>
					<p class="text-base-content/70 text-xs">
						{when(entry.at)}{entry.by ? `, ${entry.by}` : ''}
					</p>
				</li>
			{/each}
		</ol>
	{/if}
</details>
