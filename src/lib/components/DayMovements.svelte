<!--
	Tagesverlauf im Lagebild. Kennzahlen oben, darunter drei Ansichten:
	  Fahrplan  – alle Fahrten als Zeitleiste mit Status und „Jetzt“-Linie,
	  Belegung  – wie viele Personen laut Plan wann wo sind (Orte × Abfahrtszeiten, Unterorte mitgezählt),
	  Wege      – Personen mit gleichem Weg zusammengefasst, mit Namenssuche.
-->
<script lang="ts">
	import { ancestry, indexLocations, locationPath, locationTree } from '$lib/locations';
	import { plannedFrom } from '$lib/positions';
	import type { Location, Person, ScheduleItem } from '$lib/types';
	import { parseMinutes } from '$lib/utils/dates';
	import ShuttleCard from './ShuttleCard.svelte';

	let {
		shuttles,
		starts,
		people,
		locations,
		filter,
		now = null,
		canEdit = false,
		slackTest = false,
		onChange,
		onEditItem,
		tab = $bindable('plan'),
		search = $bindable(''),
		openTrip = $bindable(null)
	}: {
		shuttles: ScheduleItem[];
		starts: { personId: number; locationId: number | null }[];
		people: Person[];
		locations: Location[];
		filter: (personId: number | null) => boolean;
		// Minuten seit Mitternacht, nur wenn der Tag heute ist
		now?: number | null;
		// für die aufgeklappten Details (ShuttleCard mit Abhaken)
		canEdit?: boolean;
		slackTest?: boolean;
		onChange: () => void;
		// nur mit schedule.edit: Stift öffnet den Programmpunkt-Dialog
		onEditItem?: (item: ScheduleItem) => void;
		// von außen setzbar (Links in den Warnungen)
		tab?: 'plan' | 'load' | 'routes';
		search?: string;
		openTrip?: number | null;
	} = $props();


	const index = $derived(indexLocations(locations));
	const path = (id: number | null) => locationPath(id, index) ?? '?';
	const nameOf = $derived(new Map(people.map((p) => [p.id, p.name])));
	const byName = (a: number, b: number) => (nameOf.get(a) ?? '').localeCompare(nameOf.get(b) ?? '', 'de');
	const clock = (d: Date) => d.toLocaleTimeString('de-DE', { hour: '2-digit', minute: '2-digit' });
	const hhmm = (m: number) => `${String(Math.floor(m / 60)).padStart(2, '0')}:${String(m % 60).padStart(2, '0')}`;
	const mins = (s: ScheduleItem) => parseMinutes(s.time);

	const trips = $derived(
		shuttles
			.filter((s) => s.personIds.some(filter))
			.sort((a, b) => (mins(a) ?? 1e9) - (mins(b) ?? 1e9) || a.sortOrder - b.sortOrder || a.id - b.id)
	);
	const startOf = $derived(new Map(starts.map((s) => [s.personId, s.locationId])));
	const travellers = $derived(people.filter((p) => filter(p.id) && (startOf.get(p.id) != null || trips.some((s) => s.personIds.includes(p.id)))));

	type Status = 'done' | 'moving' | 'planned';
	const statusOf = (s: ScheduleItem): Status => (s.arrivedAt ? 'done' : s.departedAt ? 'moving' : 'planned');
	const STATUS: Record<Status, { label: (s: ScheduleItem) => string; badge: string; dot: string; edge: string }> = {
		done: { label: (s) => `angekommen ${clock(s.arrivedAt!)}`, badge: 'badge-success', dot: 'bg-success', edge: 'border-success' },
		moving: { label: (s) => `unterwegs seit ${clock(s.departedAt!)}`, badge: 'badge-warning', dot: 'bg-warning', edge: 'border-warning' },
		planned: { label: () => 'geplant', badge: 'badge-ghost', dot: 'bg-base-300', edge: 'border-base-300' }
	};
	const count = (st: Status) => trips.filter((s) => statusOf(s) === st).length;

	// Wo die „Jetzt“-Linie im Fahrplan steht: vor der ersten Fahrt, die später beginnt.
	const nowAt = $derived.by(() => {
		if (now == null) return -1;
		const i = trips.findIndex((s) => (mins(s) ?? 1e9) > now);
		return i < 0 ? trips.length : i;
	});

	// Belegung: Tagesbeginn und jede Abfahrtszeit; je Spalte Ort -> Personen (inkl. Unterorten).
	const columns = $derived([
		{ label: 'Beginn', minutes: null as number | null },
		...[...new Set(trips.map(mins).filter((m): m is number => m != null))].sort((a, b) => a - b).map((m) => ({ label: hhmm(m), minutes: m }))
	]);
	const load = $derived(
		columns.map((c) => {
			const at = new Map<number, number[]>();
			for (const p of travellers) {
				const start = startOf.get(p.id) ?? null;
				const loc = c.minutes == null ? start : plannedFrom(start, trips, p.id, c.minutes);
				if (loc == null) continue;
				for (const a of ancestry(loc, index)) at.set(a.id, [...(at.get(a.id) ?? []), p.id]);
			}
			return at;
		})
	);
	const loadRows = $derived(locationTree(locations).filter(({ loc }) => load.some((m) => m.has(loc.id))));
	const loadMax = $derived(Math.max(1, ...load.flatMap((m) => [...m.values()].map((ids) => ids.length))));
	const nowColumn = $derived(now == null ? -1 : columns.findLastIndex((c) => c.minutes == null || c.minutes <= now));

	// Wege: gleicher Tagesbeginn und gleiche Fahrten (inkl. verpasst/fährt) = eine Gruppe.
	const routes = $derived.by(() => {
		const groups = new Map<string, { start: number | null; legs: { s: ScheduleItem; missed: boolean; driver: boolean; added: boolean }[]; ids: number[] }>();
		for (const p of travellers) {
			const legs = trips
				.filter((s) => s.personIds.includes(p.id))
				.map((s) => ({ s, missed: s.missedIds.includes(p.id), driver: s.driverIds.includes(p.id), added: s.addedIds.includes(p.id) }));
			const start = startOf.get(p.id) ?? null;
			const key = `${start}|${legs.map((l) => `${l.s.id}${l.missed ? 'x' : ''}${l.driver ? 'd' : ''}${l.added ? 'a' : ''}`).join(',')}`;
			const g = groups.get(key) ?? { start, legs, ids: [] };
			g.ids.push(p.id);
			groups.set(key, g);
		}
		const q = search.trim().toLowerCase();
		return [...groups.values()]
			.map((g) => ({ ...g, ids: g.ids.filter((id) => !q || (nameOf.get(id) ?? '').toLowerCase().includes(q)).sort(byName) }))
			.filter((g) => g.ids.length)
			.sort((a, b) => b.ids.length - a.ids.length);
	});
</script>

{#snippet label(text: string)}
	<span class="text-xs font-bold tracking-widest uppercase opacity-70">{text}</span>
{/snippet}

<div class="bg-base-300 grid grid-cols-2 gap-px sm:grid-cols-4" aria-label="Kennzahlen">
	<div class="bg-base-100 flex flex-col gap-1 px-5 py-4">
		{@render label('Fahrten')}<span class="text-3xl font-light">{trips.length}</span>
	</div>
	<div class="bg-base-100 flex flex-col gap-1 px-5 py-4">
		{@render label('Unterwegs')}<span class="text-3xl font-light" class:text-warning={count('moving')}>{count('moving')}</span>
	</div>
	<div class="bg-base-100 flex flex-col gap-1 px-5 py-4">
		{@render label('Angekommen')}<span class="text-3xl font-light">{count('done')}<span class="text-base opacity-50"> / {trips.length}</span></span>
	</div>
	<div class="bg-base-100 flex flex-col gap-1 px-5 py-4">
		{@render label('Personen mit Fahrten')}<span class="text-3xl font-light">{new Set(trips.flatMap((s) => s.personIds.filter(filter))).size}</span>
	</div>
</div>

<div class="join" role="group" aria-label="Ansicht im Tagesverlauf">
	{#each [['plan', 'Fahrplan', 'fa-route'], ['load', 'Belegung', 'fa-table-cells'], ['routes', 'Wege', 'fa-people-arrows']] as [id, text, icon] (id)}
		<button class="btn btn-sm join-item {tab === id ? 'btn-primary' : ''}" aria-pressed={tab === id} onclick={() => (tab = id as typeof tab)}>
			<i class="fa-solid {icon}" aria-hidden="true"></i>
			{text}
		</button>
	{/each}
</div>

{#if trips.length === 0}
	<p class="text-base-content/60 text-sm">Keine Fahrten an diesem Tag.</p>
{:else if tab === 'plan'}
	{#snippet nowLine()}
		<li class="grid grid-cols-[4.5rem_1.5rem_1fr] items-center gap-x-3" aria-label="Jetzt, {hhmm(now ?? 0)}">
			<span class="text-error text-right text-xs font-bold tracking-widest uppercase">Jetzt</span>
			<span class="flex justify-center"><span class="bg-error h-2.5 w-2.5 rounded-full"></span></span>
			<span class="bg-error h-px"></span>
		</li>
	{/snippet}
	<ol class="flex flex-col" aria-label="Fahrplan">
		{#each trips as s, i (s.id)}
			{@const st = STATUS[statusOf(s)]}
			{@const riders = s.personIds.filter((id) => filter(id) && !s.driverIds.includes(id)).sort(byName)}
			{#if i === nowAt}{@render nowLine()}{/if}
			<li class="grid grid-cols-[4.5rem_1.5rem_1fr] gap-x-3">
				<div class="pt-3 text-right">
					<span class="text-xl font-light tabular-nums">{s.time ?? '–'}</span>
					{#if s.endTime}<span class="block text-xs opacity-60">bis {s.endTime}</span>{/if}
				</div>
				<div class="relative flex justify-center">
					<span class="bg-base-300 absolute inset-y-0 w-px" aria-hidden="true"></span>
					<span class="ring-base-100 relative mt-5 h-3 w-3 rounded-full ring-4 {st.dot}" aria-hidden="true"></span>
				</div>
				<div class="bg-base-200 my-1.5 flex flex-col gap-2 border-l-4 px-4 py-3 {st.edge}">
					<div class="flex items-center gap-2">
					<button
						type="button"
						class="flex flex-1 cursor-pointer flex-wrap items-center gap-x-3 gap-y-1 text-left"
						aria-expanded={openTrip === s.id}
						aria-controls="trip-{s.id}"
						onclick={() => (openTrip = openTrip === s.id ? null : s.id)}
					>
						<span class="flex flex-1 flex-wrap items-center gap-x-2 font-semibold">
							<span>{path(s.fromLocationId)}</span>
							<i class="fa-solid fa-arrow-right-long text-primary" aria-label="nach"></i>
							<span>{path(s.locationId)}</span>
						</span>
						<span class="badge badge-sm {st.badge}">{st.label(s)}</span>
						<span class="badge badge-sm badge-outline" title="Personen"><i class="fa-solid fa-user mr-1" aria-hidden="true"></i>{s.personIds.length}</span>
						<i class="fa-solid fa-chevron-{openTrip === s.id ? 'up' : 'down'} text-xs opacity-50" aria-hidden="true"></i>
						<span class="sr-only">Details {openTrip === s.id ? 'ausblenden' : 'anzeigen'}</span>
					</button>
					{#if onEditItem}
						<button
							type="button"
							class="btn btn-ghost btn-xs btn-square shrink-0"
							title="Bearbeiten"
							aria-label="Fahrt {s.time ?? ''} {s.locationLabel ?? ''} bearbeiten"
							onclick={() => onEditItem(s)}
						>
							<i class="fa-solid fa-pen"></i>
						</button>
					{/if}
					</div>
					{#if openTrip === s.id}
						<div id="trip-{s.id}"><ShuttleCard item={s} editor={canEdit} {onChange} {slackTest} compact /></div>
					{:else}
					<div class="flex flex-wrap gap-1 text-xs">
						{#each s.driverIds.filter(filter).sort(byName) as id (id)}
							{@const missed = s.missedIds.includes(id)}
							<span class="badge badge-sm badge-primary" class:line-through={missed} class:opacity-50={missed} class:italic={s.addedIds.includes(id)}>
								<i class="fa-solid fa-steering-wheel" aria-label="Fährt"></i>{#if s.addedIds.includes(id)}<i class="fa-solid fa-plus" title="nachträglich hinzugefügt" aria-label="nachträglich hinzugefügt"></i>{/if}{nameOf.get(id) ?? `#${id}`}
							</span>
						{/each}
						{#each riders as id (id)}
							{@const missed = s.missedIds.includes(id)}
							<span
								class="badge badge-sm bg-base-100"
								class:line-through={missed}
								class:opacity-50={missed}
								class:italic={s.addedIds.includes(id)}
								title={missed ? 'nicht mitgefahren' : s.addedIds.includes(id) ? 'nachträglich hinzugefügt' : undefined}
							>
								{#if s.addedIds.includes(id)}<i class="fa-solid fa-plus text-info" title="nachträglich hinzugefügt" aria-label="nachträglich hinzugefügt"></i>{/if}{nameOf.get(id) ?? `#${id}`}{#if missed}<span class="sr-only"> (nicht mitgefahren)</span>{/if}
							</span>
						{/each}
					</div>
					{/if}
				</div>
			</li>
		{/each}
		{#if nowAt === trips.length}{@render nowLine()}{/if}
	</ol>
{:else if tab === 'load'}
	<p class="text-base-content/60 text-xs">Personen je Ort laut Plan, jeweils nach den Fahrten, die bis zu der Uhrzeit losfahren. Orte zählen ihre Unterorte mit.</p>
	<div class="overflow-x-auto">
		<table class="table-sm table" aria-label="Belegung im Tagesverlauf">
			<thead>
				<tr>
					<th class="bg-base-100 sticky left-0">Ort</th>
					{#each columns as c, ci (c.label)}
						<th class="text-center tabular-nums" class:text-error={ci === nowColumn} aria-current={ci === nowColumn ? 'time' : undefined}>
							{c.label}{#if ci === nowColumn}<span class="block text-[0.6rem] tracking-widest uppercase">jetzt</span>{/if}
						</th>
					{/each}
				</tr>
			</thead>
			<tbody>
				{#each loadRows as { loc, depth } (loc.id)}
					<tr>
						<th class="bg-base-100 sticky left-0 font-normal whitespace-nowrap" style:padding-left="{0.75 + depth * 1.25}rem">
							{#if depth > 0}<span class="border-base-content/30 mr-1 inline-block h-2.5 w-2 border-b border-l align-top" aria-hidden="true"></span>{/if}
							<span class:font-semibold={depth === 0}>{loc.name}</span>
						</th>
						{#each load as at, ci (ci)}
							{@const ids = at.get(loc.id) ?? []}
							{@const share = ids.length / loadMax}
							<td
								class="text-center tabular-nums {share > 0.55 ? 'text-primary-content font-semibold' : ''}"
								class:outline-error={ci === nowColumn}
								style:background-color={ids.length ? `color-mix(in oklab, var(--color-primary) ${Math.round(12 + 78 * share)}%, transparent)` : undefined}
								title={ids.length ? [...ids].sort(byName).map((id) => nameOf.get(id)).join(', ') : undefined}
							>
								{ids.length || ''}
							</td>
						{/each}
					</tr>
				{/each}
			</tbody>
		</table>
	</div>
{:else}
	<input class="input input-bordered input-sm w-64" placeholder="Person suchen…" bind:value={search} aria-label="Person suchen" />
	<div class="flex flex-col gap-2">
		{#each routes as g, gi (gi)}
			<div class="bg-base-200 flex flex-col gap-2 px-4 py-3 sm:flex-row sm:items-start sm:gap-5">
				<div class="flex shrink-0 items-baseline gap-2 sm:w-28 sm:flex-col sm:gap-0">
					<span class="text-3xl leading-none font-light">{g.ids.length}</span>
					{@render label(g.ids.length === 1 ? 'Person' : 'Personen')}
				</div>
				<div class="flex min-w-0 flex-1 flex-col gap-2">
					<div class="flex flex-wrap items-center gap-1.5 text-sm" aria-label="Weg">
						<span class="badge badge-outline">{g.start != null ? path(g.start) : 'Start unbekannt'}</span>
						{#each g.legs as l (l.s.id)}
							<span class="flex items-center gap-1 text-xs opacity-60">
								<i class="fa-solid fa-arrow-right-long" aria-hidden="true"></i>{l.s.time ?? '?'}
								{#if l.driver}<i class="fa-solid fa-steering-wheel" aria-label="fährt"></i>{/if}
								{#if l.added}<i class="fa-solid fa-plus text-info" title="nachträglich hinzugefügt" aria-label="nachträglich hinzugefügt"></i>{/if}
							</span>
							<span
								class="badge {l.missed
									? 'badge-ghost line-through opacity-50'
									: l.s.arrivedAt
										? 'badge-success badge-soft'
										: l.s.departedAt
											? 'badge-warning badge-soft'
											: 'badge-outline'}"
								title={l.missed ? 'nicht mitgefahren' : l.s.arrivedAt ? 'angekommen' : l.s.departedAt ? 'unterwegs' : 'geplant'}
							>
								{path(l.s.locationId)}{#if l.missed}<span class="sr-only"> (nicht mitgefahren)</span>{/if}
							</span>
						{/each}
					</div>
					<p class="text-base-content/70 text-sm">{g.ids.map((id) => nameOf.get(id) ?? `#${id}`).join(', ')}</p>
				</div>
			</div>
		{:else}
			<p class="text-base-content/60 text-sm">Niemand gefunden.</p>
		{/each}
	</div>
{/if}
