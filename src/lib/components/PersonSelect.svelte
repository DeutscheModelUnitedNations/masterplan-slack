<!--
	Eine Person wählen, durch Tippen oder aus der Liste; null = `nobody` (z.B. „mich“). Für Handys: große
	Zeilen, 16 px Schrift (sonst zoomt iOS beim Antippen), nach der Wahl geht die Tastatur zu.
	Tastatur: ↑↓, Enter, Esc. Ohne Wahl bleibt es beim Vorigen.
-->
<script lang="ts">
	import { fold } from '#lib/locations.ts';

	let {
		id,
		people,
		value = $bindable(),
		nobody
	}: {
		id: string;
		people: { id: number; name: string }[];
		value: number | null;
		nobody: string;
	} = $props();

	const listId = $props.id();
	let open = $state(false);
	let query = $state('');
	let active = $state(0);
	let input: HTMLInputElement;

	const options = $derived([{ id: null, name: nobody }, ...people]);
	const shown = $derived(options.filter((o) => fold(o.name).includes(fold(query.trim()))));
	const chosen = $derived(options.find((o) => o.id === value)?.name ?? nobody);

	function start() {
		if (open) return;
		open = true;
		query = '';
		// Enter ohne Tippen bleibt so bei der bisherigen Wahl
		active = Math.max(
			0,
			options.findIndex((o) => o.id === value)
		);
	}
	function pick(id: number | null) {
		value = id;
		input.blur();
	}
	function onkeydown(e: KeyboardEvent) {
		if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
			if (!open) start();
			else
				active = Math.max(0, Math.min(shown.length - 1, active + (e.key === 'ArrowDown' ? 1 : -1)));
			document.getElementById(`${listId}-${active}`)?.scrollIntoView({ block: 'nearest' });
		} else if (e.key === 'Enter' && open) {
			if (shown[active]) pick(shown[active].id);
		} else if (e.key === 'Escape' && open) open = false;
		else return;
		e.preventDefault();
	}
</script>

<div class="relative min-w-0 flex-1 sm:max-w-xs">
	<span class="input bg-base-100 text-base-content w-full text-base">
		<input
			{id}
			bind:this={input}
			type="text"
			role="combobox"
			autocomplete="off"
			autocapitalize="off"
			spellcheck="false"
			enterkeyhint="done"
			placeholder="Name tippen"
			value={open ? query : chosen}
			aria-expanded={open}
			aria-controls={listId}
			aria-activedescendant={open && shown.length ? `${listId}-${active}` : undefined}
			onfocus={start}
			onclick={start}
			onblur={() => (open = false)}
			oninput={(e) => {
				query = e.currentTarget.value;
				open = true;
				active = 0;
			}}
			{onkeydown}
		/>
		<i class="ph-bold ph-caret-down text-xs opacity-60" aria-hidden="true"></i>
	</span>
	{#if open}
		<ul
			id={listId}
			role="listbox"
			aria-label="Personen"
			class="bg-base-100 text-base-content border-base-300 absolute z-20 mt-1 max-h-72 w-full overflow-y-auto border shadow-lg"
		>
			{#each shown as o, i (o.id)}
				<!-- mousedown statt click: sonst schließt der Fokusverlust die Liste vorher -->
				<li
					id="{listId}-{i}"
					role="option"
					aria-selected={o.id === value}
					class="flex min-h-11 cursor-pointer items-center justify-between gap-3 px-3 py-2 {i ===
					active
						? 'bg-base-200'
						: ''}"
					onmousemove={() => (active = i)}
					onmousedown={(e) => {
						e.preventDefault();
						pick(o.id);
					}}
				>
					<span class="min-w-0 break-words {o.id === value ? 'font-bold' : ''}">{o.name}</span>
					{#if o.id === value}<i class="ph-bold ph-check" aria-hidden="true"></i>{/if}
				</li>
			{:else}
				<li class="text-base-content/75 px-3 py-2 text-sm">Niemand heißt so.</li>
			{/each}
		</ul>
	{/if}
</div>
