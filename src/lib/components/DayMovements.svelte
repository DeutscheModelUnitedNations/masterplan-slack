<!--
	Tagesverlauf im Lagebild: alle Fahrten des Tages in Zeitreihenfolge und der Weg jeder Person
	(Tagesbeginn → Ziel jedes Shuttles), mit Status und verpassten Fahrten.
-->
<script lang="ts">
	import { indexLocations, locationPath } from '$lib/locations';
	import { timeLabel, type Location, type Person, type ScheduleItem } from '$lib/types';
	import { parseMinutes } from '$lib/utils/dates';

	let {
		shuttles,
		starts,
		people,
		locations,
		filter
	}: {
		shuttles: ScheduleItem[];
		starts: { personId: number; locationId: number | null }[];
		people: Person[];
		locations: Location[];
		filter: (personId: number | null) => boolean;
	} = $props();

	const index = $derived(indexLocations(locations));
	const path = (id: number | null) => locationPath(id, index) ?? '?';
	const nameOf = $derived(new Map(people.map((p) => [p.id, p.name])));
	const clock = (d: Date) => d.toLocaleTimeString('de-DE', { hour: '2-digit', minute: '2-digit' });
	const byTime = (a: ScheduleItem, b: ScheduleItem) =>
		(parseMinutes(a.time) ?? 1e9) - (parseMinutes(b.time) ?? 1e9) || a.sortOrder - b.sortOrder || a.id - b.id;

	const trips = $derived([...shuttles].sort(byTime).filter((s) => s.personIds.some(filter)));
	const startOf = $derived(new Map(starts.map((s) => [s.personId, s.locationId])));
	const routes = $derived(
		people
			.filter((p) => filter(p.id))
			.map((p) => ({ person: p, legs: trips.filter((s) => s.personIds.includes(p.id)) }))
			.filter((r) => r.legs.length > 0 || startOf.get(r.person.id) != null)
			.sort((a, b) => a.person.name.localeCompare(b.person.name, 'de'))
	);
	const sorted = (ids: number[]) => ids.filter(filter).sort((a, b) => (nameOf.get(a) ?? '').localeCompare(nameOf.get(b) ?? '', 'de'));
</script>

<section class="flex flex-col gap-2" aria-label="Fahrten des Tages">
	<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">Fahrten</h2>
	{#each trips as s (s.id)}
		<div class="bg-base-200 flex flex-col gap-1 px-4 py-3 text-sm">
			<div class="flex flex-wrap items-center gap-2">
				<span class="w-24 font-bold">{timeLabel(s) || 'ohne Uhrzeit'}</span>
				<span class="flex-1 font-semibold"><i class="fa-solid fa-van-shuttle text-primary mr-1" aria-hidden="true"></i>{s.locationLabel}</span>
				<span class="badge badge-sm">{s.personIds.length}</span>
				{#if s.arrivedAt}
					<span class="badge badge-success badge-sm">angekommen {clock(s.arrivedAt)}</span>
				{:else if s.departedAt}
					<span class="badge badge-warning badge-sm">unterwegs seit {clock(s.departedAt)}</span>
				{:else}
					<span class="badge badge-ghost badge-sm">geplant</span>
				{/if}
			</div>
			<div class="text-base-content/70 pl-0 sm:pl-26">
				{#each sorted(s.personIds) as id, i (id)}
					{@const missed = s.missedIds.includes(id)}
					<span class:line-through={missed} class:opacity-50={missed} title={missed ? 'nicht mitgefahren' : undefined}>
						{#if s.driverIds.includes(id)}<i class="fa-solid fa-steering-wheel" aria-label="Fährt"></i>&nbsp;{/if}{nameOf.get(id) ?? `#${id}`}</span
					>{i < sorted(s.personIds).length - 1 ? ', ' : ''}
				{/each}
			</div>
		</div>
	{:else}
		<p class="text-base-content/60 text-sm">Keine Fahrten an diesem Tag.</p>
	{/each}
</section>

<section class="flex flex-col gap-2" aria-label="Wege pro Person">
	<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">Wege pro Person</h2>
	{#each routes as { person, legs } (person.id)}
		<div class="flex flex-wrap items-baseline gap-x-2 gap-y-1 text-sm">
			<span class="w-48 shrink-0 truncate font-semibold">{person.name}</span>
			<span class="text-base-content/70">{path(startOf.get(person.id) ?? null)}</span>
			{#each legs as s (s.id)}
				{@const missed = s.missedIds.includes(person.id)}
				<span class="text-base-content/40" aria-hidden="true">→</span>
				<span class:line-through={missed} class:opacity-50={missed} title={missed ? 'nicht mitgefahren' : s.locationLabel}>
					<span class="text-base-content/60">{s.time ?? '?'}</span>
					{path(s.locationId)}
					{#if missed}<span class="sr-only">(nicht mitgefahren)</span>
					{:else if s.arrivedAt}<i class="fa-solid fa-check text-success" aria-label="angekommen"></i>
					{:else if s.departedAt}<i class="fa-solid fa-van-shuttle text-warning" aria-label="unterwegs"></i>{/if}
				</span>
			{/each}
		</div>
	{:else}
		<p class="text-base-content/60 text-sm">Noch keine Wege an diesem Tag.</p>
	{/each}
</section>
