<!--
	Personen auswählen: suchen und anhaken, oder alle bzw. eine ganze Gruppe auf einmal (an und wieder ab).
	Mit `busyOf` steht unter dem Namen, was jemand zur selben Zeit schon hat, dazu „Nur freie“. Mit `availabilityOf` sind Abwesende ausgegraut und werden von „Alle“ und Gruppen ausgelassen. Enter im Suchfeld hakt den
	ersten Treffer an, so lassen sich mehrere Namen hintereinander tippen. `extra` hängt Hinweise oder
	Knöpfe an eine Zeile.
-->
<script lang="ts">
	import { untrack, type Snippet } from 'svelte';
	import { presencesLabel, type Availability } from '#lib/presence.ts';
	import type { Group, Person } from '#lib/types.ts';

	let {
		people,
		groups = [],
		selected,
		onToggle,
		onSet,
		summary,
		disabled = false,
		availabilityOf = () => 'here',
		busyOf = () => '',
		extra
	}: {
		people: Person[];
		groups?: Group[];
		selected: Set<number>;
		onToggle: (id: number) => void;
		onSet?: (ids: number[], on: boolean) => void;
		summary?: string;
		disabled?: boolean;
		availabilityOf?: (p: Person) => Availability;
		// was die Person zur selben Zeit schon hat, leer = frei
		busyOf?: (p: Person) => string;
		extra?: Snippet<[Person]>;
	} = $props();

	let query = $state('');
	let onlySelected = $state(false);
	let onlyFree = $state(false);
	const busy = $derived(new Map(people.map((p) => [p.id, busyOf(p)])));
	const anyBusy = $derived([...busy.values()].some(Boolean));
	const availability = $derived(new Map(people.map((p) => [p.id, availabilityOf(p)])));
	// Wer beim Öffnen schon ausgewählt war, steht oben. Danach springt beim An- und Abhaken nichts.
	const first = untrack(() => new Set(selected));
	// Abwesende jeweils ganz unten
	const shown = $derived(
		people
			.filter(
				(p) =>
					p.name.toLowerCase().includes(query.trim().toLowerCase()) &&
					(!onlySelected || selected.has(p.id)) &&
					// Schon Ausgewählte bleiben stehen, sonst ließen sie sich nicht abwählen
					(!onlyFree ||
						!anyBusy ||
						selected.has(p.id) ||
						(!busy.get(p.id) && availability.get(p.id) !== 'away'))
			)
			.sort(
				(a, b) =>
					Number(first.has(b.id)) - Number(first.has(a.id)) ||
					Number(availability.get(a.id) === 'away') - Number(availability.get(b.id) === 'away')
			)
	);
	// Was „Alle“ und die Gruppen anhaken: alle, die nicht die ganze Zeit fehlen.
	const sets = $derived(
		[{ id: 0, name: 'Alle', personIds: people.map((p) => p.id) }, ...groups]
			.filter((g) => g.personIds.length)
			.map((g) => {
				const there = g.personIds.filter((id) => availability.get(id) !== 'away');
				return {
					...g,
					there,
					away: g.personIds.length - there.length,
					missing: there.filter((id) => !selected.has(id)).length
				};
			})
	);
	const setTitle = (s: (typeof sets)[number]) => {
		if (!s.there.length) return 'Zu dieser Zeit ist niemand davon da';
		if (!s.missing) return 'Alle davon abwählen';
		return `${s.missing} ${s.missing === 1 ? 'Person' : 'Personen'} hinzufügen${s.away ? `, ${s.away} abwesend` : ''}`;
	};
	const chosen = (a: Availability) =>
		people
			.filter((p) => selected.has(p.id) && availability.get(p.id) === a)
			.map((p) => p.name)
			.join(', ');
	const partly = $derived(chosen('partly'));
	const away = $derived(chosen('away'));
</script>

<div class="flex flex-col gap-3">
	<div class="flex items-baseline justify-between gap-2">
		<span class="text-sm font-bold">
			Personen <span class="text-base-content/70 font-normal" aria-live="polite">
				{summary ?? `${selected.size} ausgewählt`}
			</span>
		</span>
		{#if selected.size || onlySelected}
			<button
				type="button"
				class="link shrink-0 text-sm"
				aria-pressed={onlySelected}
				onclick={() => (onlySelected = !onlySelected)}
			>
				{onlySelected ? 'Alle zeigen' : 'Nur ausgewählte'}
			</button>
		{/if}
	</div>

	{#if onSet && !disabled && people.length}
		<div
			class="flex flex-wrap gap-1.5"
			role="group"
			aria-label="Alle oder eine ganze Gruppe an- oder abwählen"
		>
			{#each sets as s (s.id)}
				{@const full = s.there.length > 0 && !s.missing}
				<button
					type="button"
					class="btn btn-xs {full ? 'btn-picked' : 'btn-outline'}"
					aria-pressed={full}
					disabled={!s.there.length}
					onclick={() => onSet(full ? s.personIds : s.there, !full)}
					title={setTitle(s)}
				>
					<i class="ph-bold {full ? 'ph-check' : 'ph-plus'}" aria-hidden="true"></i>{s.name}
				</button>
			{/each}
		</div>
	{/if}

	{#if partly || away}
		<div role="status" class="bg-warning/15 flex flex-col gap-1 px-3 py-2 text-sm">
			{#if partly}<p><strong>Nur teilweise anwesend:</strong> {partly}</p>{/if}
			{#if away}<p><strong>Abwesend:</strong> {away}</p>{/if}
		</div>
	{/if}

	<div class="flex items-center gap-3">
		<label class="input input-sm w-full">
			<i class="ph-bold ph-magnifying-glass opacity-50" aria-hidden="true"></i>
			<input
				type="search"
				placeholder="Name suchen"
				aria-label="Name suchen"
				bind:value={query}
				onkeydown={(e) => {
					if (e.key !== 'Enter') return;
					e.preventDefault();
					if (disabled || !query.trim() || !shown[0]) return;
					// Enter wählt aus, nie ab: Wer schon dabei ist, bleibt es.
					if (!selected.has(shown[0].id)) onToggle(shown[0].id);
					query = '';
				}}
			/>
		</label>
		{#if anyBusy}<label class="flex min-h-9 shrink-0 cursor-pointer items-center gap-2 text-sm">
				<input
					type="checkbox"
					class="checkbox checkbox-sm checkbox-primary"
					bind:checked={onlyFree}
				/>
				Nur freie
			</label>{/if}
	</div>

	<ul class="grid grid-cols-1 gap-x-4 min-[26rem]:grid-cols-2">
		{#each shown as p, i (p.id)}
			{@const a = availability.get(p.id)}
			{#if i && first.has(shown[i - 1].id) && !first.has(p.id)}
				<li class="border-base-300 col-span-full my-2 border-t" aria-hidden="true"></li>
			{/if}
			<li class="group/person flex min-w-0 items-center gap-1">
				<label class="flex min-h-9 min-w-0 flex-1 cursor-pointer items-center gap-2 text-sm">
					<input
						type="checkbox"
						class="checkbox checkbox-sm checkbox-primary"
						checked={selected.has(p.id)}
						{disabled}
						onchange={() => onToggle(p.id)}
					/>
					<span class="flex min-w-0 flex-col py-0.5">
						<span
							class="truncate {a === 'away' ? 'text-base-content/60' : ''}"
							title={a === 'here' ? p.name : `${p.name}, da: ${presencesLabel(p.presences)}`}
						>
							{p.name}
						</span>
						{#if busy.get(p.id)}<span
								class="truncate text-xs leading-4 {selected.has(p.id)
									? 'text-caution'
									: 'text-base-content/70'}"
								title={busy.get(p.id)}
							>
								<span class="sr-only">Zur selben Zeit schon eingeteilt:</span>
								{busy.get(p.id)}
							</span>{/if}
					</span>
					{#if a === 'away'}<span class="text-base-content/60 text-xs">abwesend</span>{/if}
					{#if a === 'partly'}
						<i
							role="img"
							class="ph-duotone ph-clock text-caution text-sm"
							title="Nur teilweise anwesend: {presencesLabel(p.presences)}"
							aria-label="Nur teilweise anwesend: {presencesLabel(p.presences)}"
						></i>
					{/if}
				</label>
				{@render extra?.(p)}
			</li>
		{:else}
			<li class="text-base-content/70 col-span-full py-2 text-sm">
				{query
					? `Niemand heißt „${query}“.`
					: onlyFree
						? 'Niemand ist frei.'
						: people.length
							? 'Niemand ausgewählt.'
							: 'Noch keine Personen.'}
			</li>
		{/each}
	</ul>
</div>
