<!--
	Der Kalender im Ablaufplan mit Zoom, Farbwahl und „Nebeneinander“: zwei Spalten mit eigenem Filter
	(links ?filter, rechts ?rechts). Sind in beiden Personen oder Gruppen gewählt, ist die gemeinsame
	freie Zeit hervorgehoben.
-->
<script lang="ts">
	import { onMount } from 'svelte';
	import { colorizer, COLORS_BY, freeTogether, hourRange, type ColorBy } from '#lib/dayGrid.ts';
	import { filterOptions, matchesItem, selectionOf } from '#lib/filter.ts';
	import { indexLocations } from '#lib/locations.ts';
	import type { Group, Location, Person, ScheduleItem, Vehicle } from '#lib/types.ts';
	import { formatMinutes } from '#lib/utils/dates.ts';
	import { filterKeys, navigate, setFilter } from '#lib/utils/url.svelte.ts';
	import PersonFilter from './PersonFilter.svelte';
	import ScheduleCalendar, { calendarZoom } from './ScheduleCalendar.svelte';
	import Segmented from './Segmented.svelte';

	let {
		items,
		all,
		split,
		date,
		people,
		groups,
		locations,
		vehicles,
		...rest
	}: {
		// nach Suche und Filter; `all` = alle Punkte des Tages (für die Spalten)
		items: ScheduleItem[];
		all: ScheduleItem[];
		split: boolean;
		date: string | null;
		people: Person[];
		groups: Group[];
		locations: Location[];
		vehicles: Vehicle[];
		warned: Map<number, string[]>;
		openId?: number | null;
		emptyMessage: string;
		onOpen: (item: ScheduleItem) => void;
		onCreate?: (time: string) => void;
		onMove?: (item: ScheduleItem, time: string, endTime: string | null) => Promise<void>;
	} = $props();

	let by = $state<ColorBy>('art');
	onMount(() => {
		const saved = localStorage.getItem('kalender-farbe');
		by = COLORS_BY.find((c) => c.id === saved)?.id ?? 'art';
	});
	const colorsOf = $derived(colorizer(by, groups, indexLocations(locations), all));

	const options = $derived(filterOptions({ people, groups, locations, vehicles }));
	const columns = $derived(
		[
			{ name: 'Links', keys: filterKeys(), set: setFilter },
			{
				name: 'Rechts',
				keys: filterKeys('rechts'),
				set: (keys: string[]) => navigate({ rechts: keys.join('.') }, true)
			}
		].map((c) => {
			const selection = selectionOf(c.keys, groups, locations);
			return { ...c, selection, items: all.filter((i) => matchesItem(selection, i)) };
		})
	);
	const shown = $derived(split ? columns.flatMap((c) => c.items) : items);
	// Beide Spalten mit denselben Stunden, sonst stünden gleiche Zeiten nicht nebeneinander
	const range = $derived(hourRange(shown, rest.onMove ? 1 : 0));
	const free = $derived.by(() => {
		if (!split || columns.some((c) => !c.selection.people)) return null;
		const ids = new Set(columns.flatMap((c) => [...c.selection.people!]));
		return freeTogether(
			people.filter((p) => ids.has(p.id)),
			all,
			date,
			[range[0] * 60, range[1] * 60]
		);
	});
	// Ein Eintrag je Farbe, Grau steht für mehreres und kommt zuletzt
	const legend = $derived.by(() => {
		const names = new Map<string, Set<string>>();
		for (const h of shown.flatMap(colorsOf))
			names.set(h.color, (names.get(h.color) ?? new Set()).add(h.name));
		const grey = (c: string) => Number(c === 'var(--cal-0)');
		return [...names]
			.sort(([a], [b]) => grey(a) - grey(b))
			.map(([color, n]) => ({ color, name: [...n].sort().join(', ') }));
	});
</script>

<div class="flex flex-col gap-3">
	<div class="flex flex-wrap items-center gap-x-4 gap-y-2 text-sm">
		<div class="flex items-center gap-2">
			<span class="text-base-content/75">Farbe nach</span>
			<Segmented
				label="Farbe nach"
				bind:value={by}
				options={COLORS_BY}
				onchange={(v) => localStorage.setItem('kalender-farbe', v)}
			/>
		</div>
		<div class="join" role="group" aria-label="Stundenhöhe">
			{#each [[-1, 'ph-minus', 'Kleiner'], [1, 'ph-plus', 'Größer']] as const as [step, icon, label] (label)}
				<button
					type="button"
					class="btn btn-outline btn-sm btn-square join-item"
					onclick={() => calendarZoom.step(step)}
					disabled={!calendarZoom.can(step)}
					title="{label} (Strg + Mausrad)"
					aria-label={label}
				>
					<i class="ph-bold {icon}" aria-hidden="true"></i>
				</button>
			{/each}
		</div>
		<button
			type="button"
			class="btn btn-sm {split ? 'btn-picked' : 'btn-outline'}"
			aria-pressed={split}
			onclick={() => navigate({ rechts: split ? null : '' })}
		>
			<i class="{split ? 'ph-fill' : 'ph-duotone'} ph-columns" aria-hidden="true"></i> Nebeneinander
		</button>
	</div>
	{#if legend.length}
		<ul class="text-base-content/75 flex flex-wrap items-center gap-x-4 gap-y-1 text-sm">
			{#each legend as h (h.name)}
				<li class="flex items-center gap-1.5">
					<span class="size-3 shrink-0" style:background={h.color} aria-hidden="true"></span>
					{h.name}
				</li>
			{/each}
			<li>Kräftiger heißt mehr Personen: 1–3, 4–10, ab 11.</li>
		</ul>
	{/if}

	{#if split}
		{#if free}
			<p role="status" class="bg-success/15 px-4 py-2.5 text-sm">
				{#if free.length}<strong>Beide Seiten frei:</strong>
					{free
						.map(([a, b]) => `${formatMinutes(a)}–${b === 1440 ? '24:00' : formatMinutes(b)}`)
						.join(', ')}
				{:else}<strong>Keine gemeinsame freie Zeit</strong> zwischen {range[0]} und {range[1]} Uhr.{/if}
			</p>
		{:else}
			<p class="text-base-content/75 text-sm">
				Wähle in beiden Spalten Personen oder Gruppen, dann siehst du, wann beide Seiten frei sind.
			</p>
		{/if}
		<div class="grid gap-x-6 gap-y-8 md:grid-cols-2">
			{#each columns as c (c.name)}
				<section class="flex min-w-0 flex-col gap-4" aria-label={c.name}>
					<div class="flex flex-wrap gap-2">
						<PersonFilter
							{options}
							bind:picked={() => c.keys, c.set}
							placeholder="Person, Gruppe, Ort, Fahrzeug"
						/>
					</div>
					<ScheduleCalendar
						{...rest}
						items={c.items}
						{date}
						{people}
						{colorsOf}
						{range}
						free={free ?? []}
					/>
				</section>
			{/each}
		</div>
	{:else}
		<ScheduleCalendar {...rest} {items} {date} {people} {colorsOf} />
	{/if}
</div>
