<!--
	Ortsauswahl mit Baum und unscharfer Suche. Ohne Suchtext: Baum mit Einrückung und Abzweig-Symbol;
	mit Suchtext: Treffer mit vollem Pfad („Landtag › Plenarsaal“). Tastatur: ↑↓, Enter, Esc.
	Die Liste klappt direkt unter dem Feld auf (absolut positioniert); Klick daneben oder Esc schließt sie.
-->
<script lang="ts">
	import { tick } from 'svelte';
	import { descendantsOf, indexLocations, locationPath, locationTree, searchLocations } from '$lib/locations';
	import type { Location } from '$lib/types';

	let {
		locations,
		value = $bindable(null),
		noneLabel = null,
		placeholder = 'Ort wählen…',
		excludeSubtreeOf = null,
		size = 'md',
		label,
		onchange
	}: {
		locations: Location[];
		value?: number | null;
		// Eintrag für „kein Ort“; null = nicht anbieten
		noneLabel?: string | null;
		placeholder?: string;
		// Diesen Ort und alles darunter ausblenden (Eltern-Ort-Auswahl: kein Zyklus)
		excludeSubtreeOf?: number | null;
		size?: 'xs' | 'sm' | 'md';
		label: string;
		onchange?: (id: number | null) => void;
	} = $props();

	const uid = $props.id();
	let root = $state<HTMLDivElement>();
	let button = $state<HTMLButtonElement>();
	let input = $state<HTMLInputElement>();
	let isOpen = $state(false);
	let query = $state('');
	let active = $state(0);

	const index = $derived(indexLocations(locations));
	const excluded = $derived(excludeSubtreeOf != null ? descendantsOf(excludeSubtreeOf, locations) : new Set<number>());
	const childCount = $derived.by(() => {
		const map = new Map<number, number>();
		for (const l of locations) if (l.parentId != null) map.set(l.parentId, (map.get(l.parentId) ?? 0) + 1);
		return map;
	});
	type Row = { id: number | null; name: string; depth: number; path: string | null };
	const rows = $derived.by<Row[]>(() => {
		const none: Row[] = noneLabel != null && !query.trim() ? [{ id: null, name: noneLabel, depth: 0, path: null }] : [];
		if (query.trim())
			return searchLocations(locations, query, index)
				.filter((r) => !excluded.has(r.loc.id))
				.map((r) => ({ id: r.loc.id, name: r.loc.name, depth: 0, path: r.path }));
		return [...none, ...locationTree(locations).filter((t) => !excluded.has(t.loc.id)).map((t) => ({ id: t.loc.id, name: t.loc.name, depth: t.depth, path: null }))];
	});
	const shown = $derived(value != null ? (locationPath(value, index) ?? '?') : (noneLabel ?? placeholder));

	async function open() {
		if (isOpen) return close();
		query = '';
		isOpen = true;
		await tick();
		active = Math.max(0, rows.findIndex((x) => x.id === value));
		input?.focus();
		document.getElementById(`${uid}-opt-${active}`)?.scrollIntoView({ block: 'nearest' });
	}

	function pick(row: Row | undefined) {
		if (!row) return;
		value = row.id;
		onchange?.(row.id);
		close();
		button!.focus();
	}
	function close() {
		isOpen = false;
	}

	function onkey(e: KeyboardEvent) {
		if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
			e.preventDefault();
			active = (active + (e.key === 'ArrowDown' ? 1 : -1) + rows.length) % Math.max(rows.length, 1);
			document.getElementById(`${uid}-opt-${active}`)?.scrollIntoView({ block: 'nearest' });
		} else if (e.key === 'Enter') {
			e.preventDefault();
			pick(rows[active]);
		} else if (e.key === 'Escape') {
			e.preventDefault();
			e.stopPropagation(); // nicht gleich das ganze Modal schließen
			close();
			button!.focus();
		}
	}
	$effect(() => {
		query;
		active = 0;
	});
</script>

<svelte:window onpointerdown={(e) => isOpen && !root?.contains(e.target as Node) && close()} />

<div bind:this={root} class="relative">
	<button
		bind:this={button}
		type="button"
		class="select select-bordered w-full text-left {size === 'xs' ? 'select-xs' : size === 'sm' ? 'select-sm' : ''}"
		aria-label={label}
		aria-haspopup="listbox"
		aria-expanded={isOpen}
		onclick={open}
	>
		<span class="truncate" class:opacity-60={value == null && noneLabel == null}>{shown}</span>
	</button>

	{#if isOpen}
	<div class="bg-base-100 border-base-300 absolute top-full left-0 z-[1100] mt-1 flex max-h-80 w-full min-w-64 flex-col border shadow-lg">
		<div class="border-base-300 border-b p-2">
			<input
				bind:this={input}
				bind:value={query}
				class="input input-bordered input-sm w-full"
				placeholder="Suchen…"
				role="combobox"
				aria-label="{label} suchen"
				aria-expanded="true"
				aria-controls="{uid}-list"
				aria-activedescendant={rows.length ? `${uid}-opt-${active}` : undefined}
				onkeydown={onkey}
			/>
		</div>
		<ul id="{uid}-list" role="listbox" aria-label={label} class="overflow-auto py-1">
			{#each rows as row, i (row.id ?? 'none')}
				<li
					id="{uid}-opt-{i}"
					role="option"
					aria-selected={row.id === value}
					class="flex cursor-pointer items-center gap-2 py-1.5 pr-3 text-sm {i === active ? 'bg-base-200' : ''}"
					style:padding-left="{0.75 + row.depth * 1.25}rem"
					onclick={() => pick(row)}
					onmousemove={() => (active = i)}
					onkeydown={() => {}}
				>
					{#if row.depth > 0}
						<span class="border-base-content/30 -mt-2 h-3 w-2.5 shrink-0 border-b border-l" aria-hidden="true"></span>
					{/if}
					{#if row.id == null}
						<span class="italic opacity-70">{row.name}</span>
					{:else if row.path}
						<span class="min-w-0">
							<span class="font-semibold">{row.name}</span>
							{#if row.path !== row.name}<span class="text-base-content/60 block truncate text-xs">{row.path}</span>{/if}
						</span>
					{:else}
						<span class="truncate" class:font-semibold={childCount.get(row.id)}>{row.name}</span>
						{#if childCount.get(row.id)}
							<span class="badge badge-ghost badge-xs" title="Unterorte">{childCount.get(row.id)}</span>
						{/if}
					{/if}
					{#if row.id === value}<i class="fa-solid fa-check text-primary ml-auto" aria-hidden="true"></i>{/if}
				</li>
			{:else}
				<li class="text-base-content/60 px-3 py-2 text-sm">Kein Ort gefunden.</li>
			{/each}
		</ul>
	</div>
	{/if}
</div>
