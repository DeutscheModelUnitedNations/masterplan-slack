<!--
	Suche, die Personen vorschlägt (mit `hint`, z.B. wo sie gerade sind) und beliebig viele sammelt.
	Mit `bind:query` und eigenem `placeholder` ist das Feld zugleich Textsuche, etwa nach Orten.
	Tastatur: ↑↓, Enter, Esc; Rücktaste im leeren Feld nimmt die letzte wieder heraus.
-->
<script lang="ts">
	import type { Person } from '#lib/types.ts';

	let {
		people,
		picked = $bindable(),
		hint,
		query = $bindable(''),
		placeholder
	}: {
		people: Person[];
		picked: number[];
		hint?: (id: number) => string;
		query?: string;
		placeholder?: string;
	} = $props();

	const listId = $props.id();
	let open = $state(false);
	let active = $state(0);
	let input: HTMLInputElement;
	const nameOf = $derived(new Map(people.map((p) => [p.id, p.name])));
	const matches = $derived(
		people.filter(
			(p) => !picked.includes(p.id) && p.name.toLowerCase().includes(query.trim().toLowerCase())
		)
	);

	// Als Textsuche muss niemand so heißen, dann bleibt die Liste einfach weg.
	const listed = $derived(open && (matches.length > 0 || !placeholder));

	function add(id: number) {
		picked = [...picked, id];
		query = '';
		active = 0;
	}
	function remove(id: number) {
		picked = picked.filter((x) => x !== id);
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
		else if (e.key === 'Enter' && open && matches[active]) add(matches[active].id);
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
		<i class="fa-solid fa-magnifying-glass opacity-50" aria-hidden="true"></i>
		<input
			bind:this={input}
			bind:value={query}
			type="text"
			role="combobox"
			autocomplete="off"
			placeholder={placeholder ?? (picked.length ? 'Weitere Person' : 'Personen suchen')}
			aria-label={placeholder ?? 'Personen suchen'}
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
			aria-label="Personen"
			class="bg-base-100 border-base-300 absolute z-20 mt-1 max-h-80 w-full min-w-72 overflow-y-auto border shadow-lg"
		>
			{#each matches as p, i (p.id)}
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
						add(p.id);
					}}
				>
					<span class="truncate font-semibold">{p.name}</span>
					{#if hint}<span class="text-base-content/75 max-w-1/2 shrink-0 truncate text-right">
							{hint(p.id)}
						</span>{/if}
				</li>
			{:else}
				<li class="text-base-content/75 px-3 py-2 text-sm">
					{query ? `Niemand heißt „${query}“.` : 'Alle ausgewählt.'}
				</li>
			{/each}
		</ul>
	{/if}
</div>

{#if picked.length}
	<ul
		class="order-last flex basis-full flex-wrap items-center gap-1.5"
		aria-label="Ausgewählte Personen"
	>
		{#each picked as id (id)}
			<li>
				<button
					type="button"
					class="btn btn-sm bg-base-200 font-normal"
					onclick={() => remove(id)}
					aria-label="{nameOf.get(id)} entfernen"
				>
					{nameOf.get(id)} <i class="fa-solid fa-xmark opacity-60" aria-hidden="true"></i>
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
