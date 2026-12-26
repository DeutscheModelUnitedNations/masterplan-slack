<!--
	Wege als Bänder (Lagebild): die Orte des Tages als Spalten, jede Gruppe mit gleichem Weg ein Band, so
	dick wie Personen darin sind. Ein Klick zeigt Namen und Fahrten.
-->
<script lang="ts">
	import type { Snippet } from 'svelte';
	import { routeColumns, stopsIn } from '#lib/dayRoutes.ts';
	import type { ScheduleItem } from '#lib/types.ts';

	interface Way {
		start: number | null;
		legs: { s: ScheduleItem; missed: boolean }[];
		ids: number[];
	}
	let {
		ways,
		placeName,
		details
	}: {
		ways: Way[];
		placeName: (id: number) => string;
		details: Snippet<[Way]>;
	} = $props();

	// Haltestellen eines Wegs: Start, dann jedes Ziel, das jemand wirklich erreicht
	const rows = $derived(
		ways.map((way) => {
			const legs = way.legs.filter((l) => !l.missed && l.s.locationId != null);
			const start = way.start ?? legs[0]?.s.fromLocationId ?? null;
			const stops = [
				...(start == null ? [] : [{ loc: start, time: '' }]),
				...legs.map((l) => ({
					loc: l.s.locationId!,
					time: l.s.endTime ?? (l.s.time ? `ab ${l.s.time}` : '')
				}))
			];
			return { way, stops };
		})
	);
	const columns = $derived(routeColumns(rows.map((r) => r.stops.map((s) => s.loc))));
	const most = $derived(Math.max(1, ...ways.map((w) => w.ids.length)));
	const thick = (n: number) => Math.max(4, Math.round((n / most) * 28));
	let open = $state<number | null>(null);
	const cols = $derived(`grid-template-columns: repeat(${columns.length}, minmax(6.5rem, 1fr))`);
</script>

<div class="overflow-x-auto">
	<div class="flex min-w-full flex-col" style:width="max(100%, {columns.length * 6.5}rem)">
		<div class="grid" style={cols} aria-hidden="true">
			{#each columns as id, i (i)}
				<span class="px-1 pb-2 text-center text-sm leading-tight font-semibold">
					{placeName(id)}
				</span>
			{/each}
		</div>
		{#each rows as { way, stops } (way.ids[0])}
			{@const at = stopsIn(
				columns,
				stops.map((s) => s.loc)
			)}
			{@const n = way.ids.length}
			{@const isOpen = open === way.ids[0]}
			<button
				type="button"
				class="border-base-300 hover:bg-base-200 relative grid cursor-pointer border-t py-1 {isOpen
					? 'bg-base-200'
					: ''}"
				style="{cols}; min-height: {thick(n) + 34}px"
				aria-expanded={isOpen}
				onclick={() => (open = isOpen ? null : way.ids[0])}
			>
				<span class="sr-only">
					{n}
					{n === 1 ? 'Person' : 'Personen'}: {stops
						.map((s) => `${placeName(s.loc)}${s.time ? ` ${s.time}` : ''}`)
						.join(', dann ')}
				</span>
				{#if at.length > 1}<span
						class="bg-primary/40 absolute top-2"
						style:height="{thick(n)}px"
						style:left="{((at[0] + 0.5) / columns.length) * 100}%"
						style:width="{((at.at(-1)! - at[0]) / columns.length) * 100}%"
						aria-hidden="true"
					></span>{/if}
				{#each stops as s, i (i)}
					<span
						class="relative row-start-1 flex flex-col items-center gap-0.5 pt-1"
						style:grid-column={at[i] + 1}
						aria-hidden="true"
					>
						<span
							class="bg-primary text-primary-content flex items-center justify-center text-xs font-bold tabular-nums {i
								? 'w-2.5'
								: 'min-w-7 px-1.5'}"
							style:height="{Math.max(thick(n), i ? 0 : 18)}px"
						>
							{i ? '' : n}
						</span>
						<span class="text-base-content/75 text-xs tabular-nums">{s.time}</span>
					</span>
				{/each}
			</button>
			{#if isOpen}
				<div class="bg-base-200 px-4 pb-4 text-sm">{@render details(way)}</div>
			{/if}
		{/each}
	</div>
</div>
