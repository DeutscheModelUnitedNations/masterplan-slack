<!--
	Ortsauswahl wie in den anderen DMUN-Tools (Delegator SchoolPicker, Mitgliedshub ComboField): man tippt
	direkt ins Feld, darunter klappt eine daisyUI-Liste auf. Ohne Suchtext: Baum mit Einrückung; mit
	Suchtext: unscharfe Treffer mit vollem Pfad („Landtag › Plenarsaal“). Tastatur: ↑↓, Enter, Esc.
-->
<script lang="ts">
	import {
		descendantsOf,
		indexLocations,
		locationPath,
		locationTree,
		searchLocations
	} from '#lib/locations.ts';
	import type { Location } from '#lib/types.ts';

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

	const listId = $props.id();
	let open = $state(false);
	let query = $state('');
	let active = $state(0);

	const index = $derived(indexLocations(locations));
	const excluded = $derived(
		excludeSubtreeOf != null ? descendantsOf(excludeSubtreeOf, locations) : new Set<number>()
	);
	const childCount = $derived.by(() => {
		const map = new Map<number, number>();
		for (const l of locations)
			if (l.parentId != null) map.set(l.parentId, (map.get(l.parentId) ?? 0) + 1);
		return map;
	});
	type Row = { id: number | null; name: string; depth: number; path: string | null };
	const rows = $derived.by<Row[]>(() => {
		if (query.trim())
			return searchLocations(locations, query, index)
				.filter((r) => !excluded.has(r.loc.id))
				.map((r) => ({ id: r.loc.id, name: r.loc.name, depth: 0, path: r.path }));
		const none: Row[] =
			noneLabel != null ? [{ id: null, name: noneLabel, depth: 0, path: null }] : [];
		return [
			...none,
			...locationTree(locations)
				.filter((t) => !excluded.has(t.loc.id))
				.map((t) => ({ id: t.loc.id, name: t.loc.name, depth: t.depth, path: null }))
		];
	});
	const shown = $derived(value != null ? (locationPath(value, index) ?? '?') : (noneLabel ?? ''));

	function show() {
		if (open) return;
		query = '';
		open = true;
		active = Math.max(
			0,
			rows.findIndex((r) => r.id === value)
		);
		requestAnimationFrame(() =>
			document.getElementById(`${listId}-${active}`)?.scrollIntoView({ block: 'nearest' })
		);
	}
	function pick(row: Row | undefined) {
		if (!row) return;
		value = row.id;
		onchange?.(row.id);
		open = false;
	}
	function move(step: number) {
		if (!rows.length) return;
		active = (active + step + rows.length) % rows.length;
		document.getElementById(`${listId}-${active}`)?.scrollIntoView({ block: 'nearest' });
	}
	function onkeydown(e: KeyboardEvent) {
		if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
			e.preventDefault();
			if (!open) show();
			else move(e.key === 'ArrowDown' ? 1 : -1);
		} else if (e.key === 'Enter' && open) {
			e.preventDefault();
			pick(rows[active]);
		} else if (e.key === 'Escape' && open) {
			e.stopPropagation(); // nur die Liste schließen, nicht das Modal
			e.preventDefault();
			open = false;
		}
	}
</script>

<div class="relative w-full">
	<label
		class="input input-bordered w-full {size === 'xs'
			? 'input-xs'
			: size === 'sm'
				? 'input-sm'
				: ''}"
	>
		<input
			type="text"
			autocomplete="off"
			role="combobox"
			aria-label={label}
			aria-autocomplete="list"
			aria-expanded={open}
			aria-controls={listId}
			aria-activedescendant={open && rows[active] ? `${listId}-${active}` : undefined}
			placeholder={open ? shown || placeholder : placeholder}
			value={open ? query : shown}
			oninput={(e) => {
				query = e.currentTarget.value;
				active = 0;
				open = true;
			}}
			onfocus={show}
			onclick={show}
			onblur={() => (open = false)}
			{onkeydown}
		/>
		<i class="fa-solid fa-chevron-down text-base-content/50 text-xs" aria-hidden="true"></i>
	</label>
	{#if open}
		<ul
			id={listId}
			role="listbox"
			aria-label={label}
			class="menu menu-sm bg-base-100 rounded-box border-base-300 absolute top-full left-0 z-[1100] mt-1 max-h-80 w-full min-w-64 flex-nowrap overflow-y-auto border shadow-lg"
		>
			{#each rows as row, i (row.id ?? 'none')}
				<li role="option" id="{listId}-{i}" aria-selected={row.id === value}>
					<button
						type="button"
						tabindex="-1"
						class="flex items-center gap-2 {i === active ? 'menu-active' : ''}"
						style:padding-left="{0.75 + row.depth * 1.25}rem"
						onmousedown={(e) => e.preventDefault()}
						onmousemove={() => (active = i)}
						onclick={() => pick(row)}
					>
						{#if row.depth > 0}<span
								class="-mt-2 h-3 w-2.5 shrink-0 border-b border-l border-current opacity-40"
								aria-hidden="true"
							></span>{/if}
						{#if row.id == null}
							<span class="italic opacity-70">{row.name}</span>
						{:else if row.path}
							<span class="min-w-0">
								<span class="font-semibold">{row.name}</span>
								{#if row.path !== row.name}<span class="block truncate text-xs opacity-60">
										{row.path}
									</span>{/if}
							</span>
						{:else}
							<span class="truncate" class:font-semibold={childCount.get(row.id)}>{row.name}</span>
							{#if childCount.get(row.id)}<span
									class="badge badge-ghost badge-xs"
									title="Unterorte"
								>
									{childCount.get(row.id)}
								</span>{/if}
						{/if}
						{#if row.id === value}<i class="fa-solid fa-check ml-auto" aria-hidden="true"></i>{/if}
					</button>
				</li>
			{:else}
				<li class="px-3 py-2 text-sm opacity-60">Kein Ort gefunden.</li>
			{/each}
		</ul>
	{/if}
</div>
