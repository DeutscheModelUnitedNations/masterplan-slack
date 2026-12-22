<!--
	Personen auswählen: suchen und anhaken, oder alle bzw. eine ganze Gruppe auf einmal (an und wieder ab).
	Mit `availabilityOf` sind Abwesende ausgegraut und werden von „Alle“ und Gruppen ausgelassen. Enter im Suchfeld hakt den
	ersten Treffer an, so lassen sich mehrere Namen hintereinander tippen. `extra` hängt Hinweise oder
	Knöpfe an eine Zeile.
-->
<script lang="ts">
	import type { Snippet } from 'svelte';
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
		extra?: Snippet<[Person]>;
	} = $props();

	let query = $state('');
	let onlySelected = $state(false);
	const availability = $derived(new Map(people.map((p) => [p.id, availabilityOf(p)])));
	// Abwesende immer ganz unten
	const shown = $derived(
		people
			.filter(
				(p) =>
					p.name.toLowerCase().includes(query.trim().toLowerCase()) &&
					(!onlySelected || selected.has(p.id))
			)
			.sort(
				(a, b) =>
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
				class="link link-hover text-primary text-sm"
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
					class="btn btn-xs {full ? 'btn-primary' : 'btn-outline'}"
					aria-pressed={full}
					disabled={!s.there.length}
					onclick={() => onSet(full ? s.personIds : s.there, !full)}
					title={setTitle(s)}
				>
					<i class="fa-solid {full ? 'fa-check' : 'fa-plus'}" aria-hidden="true"></i>{s.name}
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
			{@const a = availability.get(p.id)}
			<li class="flex min-w-0 items-center gap-1">
				<label class="flex min-h-9 min-w-0 flex-1 cursor-pointer items-center gap-2 text-sm">
					<input
						type="checkbox"
						class="checkbox checkbox-sm checkbox-primary"
						checked={selected.has(p.id)}
						{disabled}
						onchange={() => onToggle(p.id)}
					/>
					<span
						class="truncate {a === 'away' ? 'text-base-content/60' : ''}"
						title={a === 'here' ? p.name : `${p.name}, da: ${presencesLabel(p.presences)}`}
					>
						{p.name}
					</span>
					{#if a === 'away'}<span class="text-base-content/60 text-xs">abwesend</span>{/if}
					{#if a === 'partly'}
						<i
							class="fa-solid fa-clock text-caution text-sm"
							title="Nur teilweise anwesend: {presencesLabel(p.presences)}"
							aria-label="Nur teilweise anwesend: {presencesLabel(p.presences)}"
						></i>
					{/if}
				</label>
				{@render extra?.(p)}
			</li>
		{:else}
			<li class="text-base-content/70 col-span-full py-2 text-sm">
				{query ? `Niemand heißt „${query}“.` : 'Noch keine Personen.'}
			</li>
		{/each}
	</ul>
</div>
