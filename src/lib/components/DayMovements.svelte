<!--
	Der Tag im Lagebild, drei Ansichten:
	  Fahrplan  – alle Fahrten nach Abfahrt, mit Status und „Jetzt“-Linie; aufgeklappt zum Abhaken,
	  Belegung  – wie viele Personen laut Plan wann wo sind (Orte × Abfahrtszeiten, Unterorte mitgezählt),
	  Wege      – Personen mit gleichem Weg zusammengefasst.
-->
<script lang="ts">
	import { ancestry, indexLocations, locationPath, locationTree } from '#lib/locations.ts';
	import { presentAt, presentOn } from '#lib/presence.ts';
	import { inAll } from '#lib/dayRoutes.ts';
	import { plannedFrom } from '#lib/positions.ts';
	import { vehicleLabel, type Location, type Person, type ScheduleItem } from '#lib/types.ts';
	import { parseMinutes, formatMinutes } from '#lib/utils/dates.ts';
	import FilterLink from './FilterLink.svelte';
	import RouteBands from './RouteBands.svelte';
	import Segmented from './Segmented.svelte';
	import ShuttleCard from './ShuttleCard.svelte';
	import VehicleIcon from './VehicleIcon.svelte';

	let {
		view,
		date,
		shuttles,
		starts,
		late,
		people,
		locations,
		filter,
		showTrip = () => true,
		now = null,
		canEdit = false,
		slackTest = false,
		onChange,
		onEditItem,
		openTrip = $bindable(null)
	}: {
		view: 'fahrplan' | 'belegung' | 'wege';
		// für die Anwesenheit
		date: string | null;
		shuttles: ScheduleItem[];
		starts: { personId: number; locationId: number | null }[];
		// heute überfällige Fahrten
		late: Set<number>;
		people: Person[];
		locations: Location[];
		filter: (personId: number | null) => boolean;
		// Fahrplan: nur diese Fahrten (Fahrzeugfilter)
		showTrip?: (s: ScheduleItem) => boolean;
		// Minuten seit Mitternacht, nur wenn der Tag heute ist
		now?: number | null;
		// für die aufgeklappten Details (ShuttleCard mit Abhaken)
		canEdit?: boolean;
		slackTest?: boolean;
		onChange: () => void;
		// nur mit schedule.edit: Stift öffnet den Programmpunkt-Dialog
		onEditItem?: (item: ScheduleItem) => void;
		// von außen setzbar (Links in den Warnungen)
		openTrip?: number | null;
	} = $props();

	const index = $derived(indexLocations(locations));
	const path = (id: number | null) => locationPath(id, index) ?? '?';
	const nameOf = $derived(new Map(people.map((p) => [p.id, p.name])));
	const byName = (a: number, b: number) =>
		(nameOf.get(a) ?? '').localeCompare(nameOf.get(b) ?? '', 'de');
	const clock = (d: Date) => d.toLocaleTimeString('de-DE', { hour: '2-digit', minute: '2-digit' });
	const hhmm = formatMinutes;
	const mins = (s: ScheduleItem) => parseMinutes(s.time);

	const trips = $derived(
		shuttles
			.filter((s) => s.personIds.some(filter))
			.sort(
				(a, b) => (mins(a) ?? 1e9) - (mins(b) ?? 1e9) || a.sortOrder - b.sortOrder || a.id - b.id
			)
	);
	const startOf = $derived(new Map(starts.map((s) => [s.personId, s.locationId])));
	const travellers = $derived(
		people.filter(
			(p) =>
				filter(p.id) &&
				presentOn(p.presences, date) &&
				(startOf.get(p.id) != null || trips.some((s) => s.personIds.includes(p.id)))
		)
	);

	// Was zusammen abfährt (gleiche Zeit, gleiche Strecke), steht unter einer Überschrift.
	const departures = $derived.by(() => {
		const map = new Map<string, ScheduleItem[]>();
		for (const s of trips.filter(showTrip)) {
			const key = [s.time, s.endTime, s.fromLocationId, s.locationId].join();
			map.set(key, [...(map.get(key) ?? []), s]);
		}
		return [...map].map(([key, list]) => ({
			key,
			first: list[0],
			list,
			n: new Set(list.flatMap((s) => s.personIds.filter(filter))).size
		}));
	});
	// Wo die „Jetzt“-Linie steht: vor der ersten Abfahrt, die später beginnt.
	const nowAt = $derived.by(() => {
		if (now == null) return -1;
		const i = departures.findIndex((d) => (mins(d.first) ?? 1e9) > now);
		return i < 0 ? departures.length : i;
	});

	// Belegung: Tagesbeginn und jede Abfahrtszeit; je Spalte Ort -> Personen (inkl. Unterorten).
	const columns = $derived([
		{ label: 'Beginn', minutes: null as number | null },
		...[...new Set(trips.map(mins).filter((m): m is number => m != null))]
			.sort((a, b) => a - b)
			.map((m) => ({ label: hhmm(m), minutes: m }))
	]);
	const load = $derived(
		columns.map((c) => {
			const at = new Map<number, number[]>();
			for (const p of travellers) {
				if (c.minutes != null && !presentAt(p.presences, date, c.minutes)) continue;
				const start = startOf.get(p.id) ?? null;
				const loc = c.minutes == null ? start : plannedFrom(start, trips, p.id, c.minutes);
				if (loc == null) continue;
				for (const a of ancestry(loc, index)) at.set(a.id, [...(at.get(a.id) ?? []), p.id]);
			}
			return at;
		})
	);
	const loadRows = $derived(
		locationTree(locations).filter(({ loc }) => load.some((m) => m.has(loc.id)))
	);
	const loadMax = $derived(
		Math.max(1, ...load.flatMap((m) => [...m.values()].map((ids) => ids.length)))
	);
	const nowColumn = $derived(
		now == null ? -1 : columns.findLastIndex((c) => c.minutes == null || c.minutes <= now)
	);

	// Angetippte Zellen: wer in allen ist, steht unter der Tabelle.
	type Cell = { loc: number; col: string };
	let cells = $state<Cell[]>([]);
	const sameCell = (a: Cell, b: Cell) => a.loc === b.loc && a.col === b.col;
	const idsIn = (c: Cell) => load[columns.findIndex((x) => x.label === c.col)]?.get(c.loc) ?? [];
	const chosenIds = $derived(inAll(cells.map(idsIn)).sort(byName));
	const cellLabel = (c: Cell) =>
		`${path(c.loc)}, ${c.col === 'Beginn' ? 'zu Beginn des Tages' : `nach der Abfahrt um ${c.col}`}`;
	// Unter der Maus oder mit Tastaturfokus: Zeile und Spalte sind hervorgehoben
	let over = $state<Cell | null>(null);
	let bands = $state(false);

	// Wege: gleicher Tagesbeginn und gleiche Fahrten (inkl. verpasst/fährt) = eine Gruppe.
	const routes = $derived.by(() => {
		const groups = new Map<
			string,
			{
				start: number | null;
				legs: { s: ScheduleItem; missed: boolean; driver: boolean; added: boolean }[];
				ids: number[];
			}
		>();
		for (const p of travellers) {
			const legs = trips
				.filter((s) => s.personIds.includes(p.id))
				.map((s) => ({
					s,
					missed: s.missedIds.includes(p.id),
					driver: s.driverIds.includes(p.id),
					added: s.addedIds.includes(p.id)
				}));
			const start = startOf.get(p.id) ?? null;
			const key = `${start}|${legs.map((l) => `${l.s.id}${l.missed ? 'x' : ''}${l.driver ? 'd' : ''}${l.added ? 'a' : ''}`).join(',')}`;
			const g = groups.get(key) ?? { start, legs, ids: [] };
			g.ids.push(p.id);
			groups.set(key, g);
		}
		return [...groups.values()]
			.map((g) => ({ ...g, ids: g.ids.sort(byName) }))
			.sort((a, b) => b.ids.length - a.ids.length || byName(a.ids[0], b.ids[0]));
	});
</script>

{#snippet who(s: ScheduleItem, ids: number[])}
	{#each ids as id, i (id)}{@const missed = s.missedIds.includes(id)}{#if i}{', '}{/if}<span
			class={missed ? 'line-through opacity-60' : ''}
			title={missed
				? 'nicht mitgefahren'
				: s.addedIds.includes(id)
					? 'nachträglich hinzugefügt'
					: undefined}
		>
			{#if s.addedIds.includes(id)}<i
					role="img"
					class="ph-bold ph-plus mr-0.5 text-xs"
					aria-label="nachträglich hinzugefügt"
				></i>{/if}<FilterLink kind="p" {id}>
				{nameOf.get(id) ?? `#${id}`}
			</FilterLink>{#if missed}<span class="sr-only"> (nicht mitgefahren) </span>{/if}
		</span>{/each}
{/snippet}

{#snippet everyone(ids: number[])}
	{#each ids as id, i (id)}{#if i}{', '}{/if}<FilterLink kind="p" {id}>
			{nameOf.get(id) ?? `#${id}`}
		</FilterLink>{/each}
{/snippet}

{#snippet way(g: (typeof routes)[number])}
	<p class="flex flex-wrap items-baseline gap-x-2 gap-y-1">
		<span>
			<FilterLink kind="o" id={g.start}>
				{g.start != null ? path(g.start) : 'Start unbekannt'}
			</FilterLink>
		</span>
		{#each g.legs as l (l.s.id)}
			<span
				class="flex items-baseline gap-x-2 {l.missed ? 'line-through opacity-60' : ''}"
				title={l.missed
					? 'nicht mitgefahren'
					: l.s.arrivedAt
						? 'angekommen'
						: l.s.departedAt
							? 'unterwegs'
							: 'geplant'}
			>
				<span class="text-base-content/75 tabular-nums">
					{#if l.driver}<i
							role="img"
							class="ph-fill ph-steering-wheel"
							title="fährt"
							aria-label="fährt"
						></i>{/if}
					{#if l.added}<i
							role="img"
							class="ph-bold ph-plus"
							title="nachträglich hinzugefügt"
							aria-label="nachträglich hinzugefügt"
						></i>{/if}
					{l.s.time ?? '?'}
					<i role="img" class="ph-bold ph-arrow-right" aria-label="nach"></i>
				</span>
				<span>
					<FilterLink kind="o" id={l.s.locationId}>
						{path(l.s.locationId)}
					</FilterLink>{#if l.missed}<span class="sr-only">
							(nicht mitgefahren)
						</span>{:else if l.s.arrivedAt}<i
							role="img"
							class="ph-bold ph-check ml-1 text-xs"
							aria-label="angekommen"
						></i>{/if}
				</span>
			</span>
		{/each}
	</p>
{/snippet}

{#if trips.length === 0}
	<p class="text-base-content/70 text-sm">
		Keine Fahrten gefunden. Shuttles werden im Ablaufplan angelegt.
	</p>
{:else if view === 'fahrplan'}
	{#snippet nowLine()}
		<li class="flex items-center gap-3 py-1" aria-label="Jetzt, {hhmm(now ?? 0)}">
			<span class="text-danger w-14 shrink-0 text-right text-sm font-bold tabular-nums">
				{hhmm(now ?? 0)}
			</span>
			<span class="bg-error h-0.5 w-full rounded-full" aria-hidden="true"></span>
		</li>
	{/snippet}
	<ol class="flex flex-col" aria-label="Fahrplan">
		{#each departures as d, i (d.key)}
			{#if i === nowAt}{@render nowLine()}{/if}
			<li class="border-base-300 grid grid-cols-[3.5rem_minmax(0,1fr)] gap-x-3 border-t py-4">
				<div class="text-right">
					<strong class="text-lg leading-6 tabular-nums">{d.first.time ?? '–'}</strong>
					{#if d.first.endTime}<span class="text-base-content/75 block text-xs">
							bis {d.first.endTime}
						</span>{/if}
				</div>
				<div class="flex min-w-0 flex-col gap-1">
					<h3 class="flex flex-wrap items-baseline gap-x-2 text-lg leading-6 font-bold">
						<FilterLink kind="o" id={d.first.fromLocationId}>
							{path(d.first.fromLocationId)}
						</FilterLink>
						<i role="img" class="ph-bold ph-arrow-right text-sm" aria-label="nach"></i>
						<FilterLink kind="o" id={d.first.locationId}>{path(d.first.locationId)}</FilterLink>
						{#if d.list.length > 1}<span class="text-base-content/75 ml-auto text-sm font-normal">
								{d.n}
								{d.n === 1 ? 'Person' : 'Personen'} in {d.list.length} Fahrzeugen
							</span>{/if}
					</h3>
					{#each d.list as s (s.id)}
						{@const open = openTrip === s.id}
						{@const riders = s.personIds
							.filter((id) => filter(id) && !s.driverIds.includes(id))
							.sort(byName)}
						{@const drivers = s.driverIds.filter(filter).sort(byName)}
						<div class="flex items-start gap-1">
							<span
								class="my-2 w-1.5 shrink-0 self-stretch rounded-full {s.arrivedAt
									? 'bg-success'
									: s.departedAt
										? 'bg-warning'
										: 'bg-base-content/30'}"
								aria-hidden="true"
							></span>
							<div class="flex min-w-0 flex-1 flex-col py-1 text-sm">
								<button
									type="button"
									class="hover:bg-base-200 flex w-full cursor-pointer items-baseline gap-3 px-2 py-1 text-left"
									aria-expanded={open}
									aria-controls="trip-{s.id}"
									onclick={() => (openTrip = open ? null : s.id)}
								>
									<span class="flex min-w-0 flex-1 flex-wrap gap-x-3">
										<span class="font-semibold">{s.title || 'Shuttle'}</span>
										{#if s.arrivedAt}<span class="text-success-content/80 dark:text-success">
												angekommen {clock(s.arrivedAt)}
											</span>
										{:else if s.departedAt}<span class="text-caution">
												unterwegs seit {clock(s.departedAt)}
											</span>{/if}
										{#if late.has(s.id)}<span class="text-caution font-semibold">
												<i class="ph-fill ph-warning" aria-hidden="true"></i> nicht abgehakt
											</span>{/if}
									</span>
									<span class="w-8 shrink-0 text-right font-bold" title="Personen">
										{s.personIds.length}
									</span>
									<i
										class="ph-bold ph-caret-{open ? 'up' : 'down'} text-xs opacity-60"
										aria-hidden="true"
									></i>
									<span class="sr-only">Details {open ? 'ausblenden' : 'anzeigen'}</span>
								</button>
								<!-- Neben dem Knopf statt darin: Fahrzeug und Namen sind Links -->
								{#if s.vehicle}<span class="text-base-content/75 px-2">
										<VehicleIcon vehicle={s.vehicle} class="mr-1" /><FilterLink
											kind="f"
											id={s.vehicleId}
										>
											{vehicleLabel(s.vehicle)}
										</FilterLink>
									</span>{/if}
								<span class="text-base-content/75 px-2 {open ? '' : 'line-clamp-2'}">
									{#if drivers.length}<i
											role="img"
											class="ph-fill ph-steering-wheel mr-1"
											aria-label="Fährt"
										></i><strong class="text-base-content">
											{@render who(s, drivers)}
										</strong>{riders.length ? ', ' : ''}{/if}{@render who(s, riders)}
								</span>
							</div>
							{#if onEditItem}
								<button
									type="button"
									class="btn btn-ghost btn-sm btn-square mt-1 shrink-0"
									title="Bearbeiten"
									aria-label="{s.title || 'Fahrt'} um {s.time ?? '–'} bearbeiten"
									onclick={() => onEditItem(s)}
								>
									<i class="ph-duotone ph-pencil-simple" aria-hidden="true"></i>
								</button>
							{/if}
						</div>
						{#if open}
							<div id="trip-{s.id}" class="bg-base-200 p-4">
								<ShuttleCard item={s} editor={canEdit} {onChange} {slackTest} compact />
							</div>
						{/if}
					{/each}
				</div>
			</li>
		{/each}
		{#if nowAt === departures.length}{@render nowLine()}{/if}
	</ol>
{:else if view === 'belegung'}
	<p class="text-base-content/75 text-sm">
		Personen je Ort laut Plan, jeweils nach der Abfahrt. Unterorte zählen mit. Tippe auf eine Zahl,
		um die Namen zu sehen, oder auf mehrere: dann siehst du, wer überall dabei ist.
	</p>
	<p class="min-h-5 text-sm max-sm:hidden" aria-hidden="true">
		{#if over}<strong>{idsIn(over).length}</strong>
			{idsIn(over).length === 1 ? 'Person' : 'Personen'}: {cellLabel(over)}{/if}
	</p>
	<div class="overflow-x-auto">
		<table class="table-sm table" aria-label="Belegung im Tagesverlauf">
			<thead>
				<tr>
					<th class="bg-base-100 sticky left-0">Ort</th>
					{#each columns as c, ci (c.label)}
						<th
							class="text-center tabular-nums {over?.col === c.label ? 'bg-base-300' : ''}"
							class:text-danger={ci === nowColumn}
							aria-current={ci === nowColumn ? 'time' : undefined}
						>
							{c.label}{#if ci === nowColumn}<span class="block text-xs">jetzt</span>{/if}
						</th>
					{/each}
				</tr>
			</thead>
			<tbody>
				{#each loadRows as { loc, depth } (loc.id)}
					<tr>
						<th
							class="sticky left-0 font-normal whitespace-nowrap {over?.loc === loc.id
								? 'bg-base-300'
								: 'bg-base-100'}"
							style:padding-left="{0.75 + depth * 1.25}rem"
						>
							{#if depth > 0}<span
									class="border-base-content/30 mr-1 inline-block h-2.5 w-2 border-b border-l align-top"
									aria-hidden="true"
								></span>{/if}
							<span class:font-semibold={depth === 0}>
								<FilterLink kind="o" id={loc.id}>{loc.name}</FilterLink>
							</span>
						</th>
						{#each load as at, ci (ci)}
							{@const ids = at.get(loc.id) ?? []}
							{@const share = ids.length / loadMax}
							<td
								class="p-0 text-center tabular-nums {share > 0.55
									? 'text-primary-content font-semibold'
									: ''}"
								class:outline-error={ci === nowColumn}
								style:background-color={ids.length
									? `color-mix(in oklab, var(--color-primary) ${Math.round(12 + 78 * share)}%, transparent)`
									: over && (over.loc === loc.id || over.col === columns[ci].label)
										? 'var(--color-base-200)'
										: undefined}
							>
								{#if ids.length}
									{@const cell = { loc: loc.id, col: columns[ci].label }}
									{@const picked = cells.some((c) => sameCell(c, cell))}
									<button
										class="h-9 w-full cursor-pointer {picked
											? 'outline-base-content outline-2 -outline-offset-2'
											: ''}"
										aria-pressed={picked}
										aria-label="{loc.name}, {columns[ci].label}: {ids.length} {ids.length === 1
											? 'Person'
											: 'Personen'}"
										onclick={() =>
											(cells = picked ? cells.filter((c) => !sameCell(c, cell)) : [...cells, cell])}
										onpointerenter={() => (over = cell)}
										onpointerleave={() => (over = null)}
										onfocus={() => (over = cell)}
										onblur={() => (over = null)}
									>
										{ids.length}
									</button>
								{/if}
							</td>
						{/each}
					</tr>
				{/each}
			</tbody>
		</table>
	</div>
	{#if cells.length}
		<section class="bg-base-200 flex flex-col gap-2 p-4" aria-live="polite">
			<div class="flex flex-wrap items-start gap-x-4 gap-y-2">
				<div class="min-w-0 flex-1">
					{#each cells as c (`${c.loc} ${c.col}`)}<h3 class="font-bold">{cellLabel(c)}</h3>{/each}
				</div>
				<button type="button" class="btn btn-ghost btn-sm" onclick={() => (cells = [])}>
					Auswahl aufheben
				</button>
			</div>
			<p class="text-sm">
				{#if !chosenIds.length}{cells.length > 1
						? 'Keine Überschneidung: niemand ist in allen gewählten Zellen.'
						: 'Niemand.'}
				{:else}{chosenIds.length}
					{chosenIds.length === 1 ? 'Person' : 'Personen'}{cells.length > 1
						? ' in allen gewählten Zellen'
						: ''}{/if}
			</p>
			<ul class="gap-x-4 text-sm leading-6 [column-width:11rem]">
				{#each chosenIds as id (id)}<li class="truncate">
						<FilterLink kind="p" {id}>{nameOf.get(id)}</FilterLink>
					</li>{/each}
			</ul>
		</section>
	{/if}
{:else}
	<div>
		<Segmented
			label="Darstellung"
			bind:value={() => (bands ? 'bands' : 'list'), (v) => (bands = v === 'bands')}
			options={[
				{ id: 'list', label: 'Liste' },
				{ id: 'bands', label: 'Bänder' }
			]}
		/>
	</div>
	{#if bands}
		<p class="text-base-content/75 text-sm">
			Orte in der Reihenfolge des Tages. Jedes Band sind Personen mit demselben Weg, je dicker,
			desto mehr. Darunter steht die Ankunft (ohne Endzeit die Abfahrt, „ab“). Antippen zeigt Namen
			und Fahrten.
		</p>
		<RouteBands ways={routes} placeName={(id) => index.get(id)?.name ?? '?'}>
			{#snippet details(g)}
				<p class="py-2 font-semibold">{@render everyone(g.ids)}</p>
				{@render way(g as (typeof routes)[number])}
			{/snippet}
		</RouteBands>
	{:else}
		<ul class="flex flex-col">
			{#each routes as g (g.ids[0])}
				<li
					class="border-base-300 grid gap-x-8 gap-y-1 border-t py-3 text-sm lg:grid-cols-[minmax(0,2fr)_minmax(0,3fr)]"
				>
					<p class="font-semibold">
						{@render everyone(g.ids)}
					</p>
					{@render way(g)}
				</li>
			{/each}
		</ul>
	{/if}
{/if}
