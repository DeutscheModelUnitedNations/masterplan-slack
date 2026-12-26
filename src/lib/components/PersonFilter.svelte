<!--
	Suche, die Personen, Gruppen usw. vorschlägt (mit `hint`, z. B. wo jemand gerade ist) und beliebig viele
	sammelt. Gewählt werden Schlüssel wie „p12“ (siehe #lib/filter).
	Mit `bind:query` und eigenem `placeholder` ist das Feld zugleich Textsuche, etwa nach Orten.
	Tastatur: ↑↓, Enter, Esc; Rücktaste im leeren Feld nimmt die letzte wieder heraus.
-->
<script lang="ts">
	import type { FilterOption } from '#lib/filter.ts';

	let {
		options,
		picked = $bindable(),
		hint,
		query = $bindable(''),
		placeholder
	}: {
		options: FilterOption[];
		picked: string[];
		hint?: (key: string) => string | undefined;
		query?: string;
		placeholder?: string;
	} = $props();

	const listId = $props.id();
	let open = $state(false);
	let active = $state(0);
	let input: HTMLInputElement;
	const nameOf = $derived(new Map(options.map((o) => [o.key, o.name])));
	const matches = $derived(
		options.filter(
			(o) => !picked.includes(o.key) && o.name.toLowerCase().includes(query.trim().toLowerCase())
		)
	);

	// Als Textsuche muss niemand so heißen, dann bleibt die Liste einfach weg.
	const listed = $derived(open && (matches.length > 0 || !placeholder));

	function add(key: string) {
		picked = [...picked, key];
		query = '';
		active = 0;
	}
	function remove(key: string) {
		picked = picked.filter((x) => x !== key);
		input.focus();
	}
	function move(by: number) {
		open = true;
		active = Math.max(0, Math.min(matches.length - 1, active + by));
		document.getElementById(`${listId}-${active}`)?.scrollIntoView({ block: 'nearest' });
	}
	function onkeydown(e: KeyboardEvent) {
		if (e.key === 'ArrowDown') move(open ? 1 : 0);
		else if (e.key === 'ArrowUp') move(-1);
		else if (e.key === 'Enter' && open && matches[active]) add(matches[active].key);
		else if (e.key === 'Escape' && (open || query)) {
			// Als Textsuche schließt Esc erst die Liste, der Text filtert weiter.
			if (!placeholder || !listed) query = '';
			open = false;
		} else if (e.key === 'Backspace' && !query && picked.length) picked = picked.slice(0, -1);
		else return;
		e.preventDefault();
	}
</script>

<div class="relative min-w-40 flex-1 sm:max-w-72">
	<label class="input input-sm w-full">
		<i class="ph-bold ph-magnifying-glass opacity-50" aria-hidden="true"></i>
		<input
			bind:this={input}
			bind:value={query}
			type="text"
			role="combobox"
			autocomplete="off"
			placeholder={placeholder ?? (picked.length ? 'Weitere' : 'Person oder Gruppe')}
			aria-label={placeholder ?? 'Nach Person oder Gruppe filtern'}
			aria-expanded={listed}
			aria-controls={listId}
			aria-activedescendant={open && matches.length ? `${listId}-${active}` : undefined}
			onfocus={() => (open = true)}
			onclick={() => (open = true)}
			onblur={() => (open = false)}
			oninput={() => {
				open = true;
				active = 0;
			}}
			{onkeydown}
		/>
	</label>
	{#if listed}
		<ul
			id={listId}
			role="listbox"
			aria-label="Vorschläge"
			class="bg-base-100 border-base-300 absolute z-20 mt-1 max-h-80 w-full min-w-72 overflow-y-auto border shadow-lg"
		>
			{#each matches as o, i (o.key)}
				{@const note = hint?.(o.key) ?? o.note}
				<!-- mousedown statt click: sonst schließt der Fokusverlust die Liste vorher -->
				<li
					id="{listId}-{i}"
					role="option"
					aria-selected={i === active}
					class="flex min-h-9 cursor-pointer items-center justify-between gap-3 px-3 py-1.5 text-sm {i ===
					active
						? 'bg-base-200'
						: ''}"
					onmousemove={() => (active = i)}
					onmousedown={(e) => {
						e.preventDefault();
						add(o.key);
					}}
				>
					<span class="truncate font-semibold">{o.name}</span>
					{#if note}<span class="text-base-content/75 max-w-1/2 shrink-0 truncate text-right">
							{note}
						</span>{/if}
				</li>
			{:else}
				<li class="text-base-content/75 px-3 py-2 text-sm">
					{query ? `Nichts gefunden für „${query}“.` : 'Alle ausgewählt.'}
				</li>
			{/each}
		</ul>
	{/if}
</div>

{#if picked.length}
	<ul class="order-last flex basis-full flex-wrap items-center gap-1.5" aria-label="Aktive Filter">
		{#each picked as key (key)}
			<li>
				<button
					type="button"
					class="btn btn-sm bg-base-200 font-normal"
					onclick={() => remove(key)}
					aria-label="{nameOf.get(key) ?? '…'} entfernen"
				>
					{nameOf.get(key) ?? '…'} <i class="ph-bold ph-x opacity-60" aria-hidden="true"></i>
				</button>
			</li>
		{/each}
		{#if picked.length > 1}<li>
				<button type="button" class="btn btn-ghost btn-sm" onclick={() => (picked = [])}>
					Alle entfernen
				</button>
			</li>{/if}
	</ul>
{/if}
