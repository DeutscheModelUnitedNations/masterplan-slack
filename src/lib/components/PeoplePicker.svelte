<!--
	Personen auswählen: suchen und anhaken, oder eine ganze Gruppe auf einmal (an und wieder ab). Enter im Suchfeld hakt den
	ersten Treffer an, so lassen sich mehrere Namen hintereinander tippen. `extra` hängt Hinweise oder
	Knöpfe an eine Zeile.
-->
<script lang="ts">
	import type { Snippet } from 'svelte';
	import type { Group, Person } from '$lib/types';

	let {
		people,
		groups = [],
		selected,
		onToggle,
		onSet,
		summary,
		disabled = false,
		extra
	}: {
		people: Person[];
		groups?: Group[];
		selected: Set<number>;
		onToggle: (id: number) => void;
		onSet?: (ids: number[], on: boolean) => void;
		summary?: string;
		disabled?: boolean;
		extra?: Snippet<[Person]>;
	} = $props();

	let query = $state('');
	let onlySelected = $state(false);
	const shown = $derived(
		people.filter((p) => p.name.toLowerCase().includes(query.trim().toLowerCase()) && (!onlySelected || selected.has(p.id)))
	);
	const missing = (g: Group) => g.personIds.filter((id) => !selected.has(id));
</script>

<div class="flex flex-col gap-3">
	<div class="flex items-baseline justify-between gap-2">
		<span class="text-sm font-bold">Personen <span class="text-base-content/70 font-normal" aria-live="polite">{summary ?? `${selected.size} ausgewählt`}</span></span>
		{#if selected.size || onlySelected}
			<button type="button" class="link link-hover text-primary text-sm" aria-pressed={onlySelected} onclick={() => (onlySelected = !onlySelected)}>
				{onlySelected ? 'Alle zeigen' : 'Nur ausgewählte'}
			</button>
		{/if}
	</div>

	{#if onSet && !disabled && groups.length}
		<div class="flex flex-wrap gap-1.5" role="group" aria-label="Ganze Gruppe an- oder abwählen">
			{#each groups.filter((g) => g.personIds.length) as g (g.id)}
				{@const n = missing(g).length}
				<button
					type="button"
					class="btn btn-xs {n ? 'btn-outline' : 'btn-primary'}"
					aria-pressed={!n}
					onclick={() => onSet(g.personIds, n > 0)}
					title={n ? `${n} ${n === 1 ? 'Person' : 'Personen'} hinzufügen` : 'Ganze Gruppe abwählen'}
				>
					<i class="fa-solid {n ? 'fa-plus' : 'fa-check'}" aria-hidden="true"></i>{g.name}
				</button>
			{/each}
		</div>
	{/if}

	<label class="input input-sm w-full">
		<i class="fa-solid fa-magnifying-glass opacity-50" aria-hidden="true"></i>
		<input
			type="search"
			placeholder="Name suchen"
			aria-label="Name suchen"
			bind:value={query}
			onkeydown={(e) => {
				if (e.key !== 'Enter') return;
				e.preventDefault();
				if (disabled || !query.trim() || !shown[0]) return;
				onToggle(shown[0].id);
				query = '';
			}}
		/>
	</label>

	<ul class="grid grid-cols-1 gap-x-4 min-[26rem]:grid-cols-2">
		{#each shown as p (p.id)}
			<li class="flex min-w-0 items-center gap-1">
				<label class="flex min-h-9 min-w-0 flex-1 cursor-pointer items-center gap-2 text-sm">
					<input type="checkbox" class="checkbox checkbox-sm checkbox-primary" checked={selected.has(p.id)} {disabled} onchange={() => onToggle(p.id)} />
					<span class="truncate" title={p.name}>{p.name}</span>
				</label>
				{@render extra?.(p)}
			</li>
		{:else}
			<li class="text-base-content/70 col-span-full py-2 text-sm">{query ? `Niemand heißt „${query}“.` : 'Noch keine Personen.'}</li>
		{/each}
	</ul>
</div>
