<!-- Ein Programmpunkt nur zum Ansehen (Mein Plan, oder Ablaufplan ohne Bearbeitungsrecht): Zeit, Ort mit Karte, Personen. -->
<script lang="ts">
	import type { Snippet } from 'svelte';
	import { fetchRoute, type Route } from '#lib/api/places.ts';
	import { availability, type Availability } from '#lib/presence.ts';
	import { indexLocations, locationCoords, routeUrls } from '#lib/locations.ts';
	import { isShuttle } from '#lib/shuttles.ts';
	import { timeLabel, type Location, type Person, type ScheduleItem } from '#lib/types.ts';
	import FilterLink from './FilterLink.svelte';
	import LocationMap from './LocationMap.svelte';
	import SidePanel from './SidePanel.svelte';

	let {
		item,
		date = null,
		people = [],
		locations = [],
		onClose,
		shuttle
	}: {
		item: ScheduleItem;
		// Datum des Tags, für die Anwesenheit
		date?: string | null;
		people?: Person[];
		locations?: Location[];
		onClose: () => void;
		// Fahrt zum Abhaken (Mein Plan); nennt Strecke, Adresse und Personen schon selbst
		shuttle?: Snippet<[ScheduleItem]>;
	} = $props();

	const to = $derived(
		item.location?.lat != null && item.location.lng != null
			? { lat: item.location.lat, lng: item.location.lng }
			: null
	);
	const from = $derived(
		isShuttle(item) && item.fromLocationId != null
			? locationCoords(item.fromLocationId, indexLocations(locations))
			: null
	);
	const links = $derived(routeUrls(item.location));
	let route = $state<Route | null>(null);
	$effect(() => {
		route = null;
		if (!from || !to) return;
		let stale = false;
		fetchRoute(from, to).then((r) => {
			if (!stale) route = r;
		});
		return () => {
			stale = true;
		};
	});
	const names = $derived(
		item.team?.map((name, id) => ({
			id,
			name,
			driver: false,
			lead: false,
			noDriving: false,
			presence: 'here' as Availability
		})) ??
			item.personIds
				.map((id) => {
					const p = people.find((p) => p.id === id);
					return {
						id,
						name: p?.name ?? '',
						driver: item.driverIds.includes(id),
						lead: item.responsibleIds.includes(id),
						noDriving: !!p?.noDriving,
						presence: availability(p?.presences, date, item.time, item.endTime)
					};
				})
				.filter((p) => p.name)
				.sort(
					(a, b) =>
						Number(b.driver || b.lead) - Number(a.driver || a.lead) ||
						a.name.localeCompare(b.name, 'de')
				)
	);
	// Mein Plan bringt die Namen mit, sonst aus der Personenliste
	const leads = $derived(
		item.responsible ??
			item.responsibleIds.map((id) => people.find((p) => p.id === id)?.name).filter(Boolean)
	);
</script>

<SidePanel title={item.title} subtitle={timeLabel(item) || 'ohne Uhrzeit'} {onClose}>
	{#if item.info || item.chore || (item.teamInfo && !item.team)}
		<p class="flex gap-2">
			{#if item.info}<span class="badge badge-ghost">Hinweis</span>{/if}
			{#if item.chore}<span class="badge badge-ghost">Aufgabe</span>{/if}
			{#if item.teamInfo && !item.team}<span class="badge badge-ghost">Team-Info</span>{/if}
		</p>
	{/if}

	{@render shuttle?.(item)}

	{#if leads.length}
		<section class="flex flex-col gap-1">
			<h3 class="text-sm font-bold">
				<i class="ph-fill ph-crown mr-1" aria-hidden="true"></i>Verantwortlich
			</h3>
			<p>{leads.join(', ')}</p>
		</section>
	{/if}

	{#if shuttle ? to : (item.locationLabel ?? item.location)}
		<section class="flex flex-col gap-2">
			<h3 class="text-sm font-bold">{shuttle ? 'Ziel' : isShuttle(item) ? 'Strecke' : 'Ort'}</h3>
			{#if !shuttle}
				<p>{item.locationLabel ?? item.location?.name}</p>
				{#if item.location?.address}<p class="text-base-content/70 text-sm">
						{item.location.address}
					</p>{/if}
			{/if}
			{#if to}<LocationMap
					lat={to.lat}
					lng={to.lng}
					height="220px"
					{from}
					line={route?.coordinates ?? null}
				/>{/if}
			{#if route}
				<p class="text-sm">
					Fahrtzeit ca. <strong>{Math.max(1, Math.round(route.duration / 60))} Min.</strong>
					({(route.distance / 1000).toLocaleString('de-DE', { maximumFractionDigits: 1 })} km mit dem
					Auto)
				</p>
			{/if}
			{#if links && !shuttle}
				<p class="flex flex-wrap gap-2">
					<a class="btn btn-outline btn-sm" href={links.google} target="_blank" rel="noopener">
						Route in Google Maps
					</a>
					<a class="btn btn-outline btn-sm" href={links.apple} target="_blank" rel="noopener">
						Route in Apple Karten
					</a>
				</p>
			{/if}
		</section>
	{/if}

	{#if names.length && !shuttle}
		<section class="flex flex-col gap-2">
			<h3 class="text-sm font-bold">
				{item.team ? 'Mit dir eingeteilt' : 'Personen'}
				<span class="text-base-content/70 font-normal">{names.length}</span>
			</h3>
			<ul class="grid grid-cols-2 gap-x-4 gap-y-1 text-sm">
				{#each names as p (p.id)}
					<li class="truncate {p.presence === 'away' ? 'text-base-content/60' : ''}">
						{#if p.driver}<i
								role="img"
								class="ph-fill ph-steering-wheel mr-1 {p.noDriving ? 'text-error' : ''}"
								title={p.noDriving ? 'Fährt, kann/will aber nicht fahren' : 'Fährt'}
								aria-label={p.noDriving ? 'Fährt, kann/will aber nicht fahren' : 'Fährt'}
							></i>{:else if p.lead}<i
								role="img"
								class="ph-fill ph-crown mr-1"
								title="Verantwortlich"
								aria-label="Verantwortlich"
							></i>{/if}<FilterLink kind="p" id={item.team ? null : p.id}>
							{p.name}
						</FilterLink>{#if p.presence === 'away'}{' '}(abwesend){:else if p.presence === 'partly'}<i
								role="img"
								class="ph-duotone ph-clock text-caution ml-1"
								title="Nur teilweise anwesend"
								aria-label="Nur teilweise anwesend"
							></i>{/if}
					</li>
				{/each}
			</ul>
		</section>
	{/if}
	{#if !item.locationLabel && !item.location && !names.length}
		<p class="text-base-content/70 text-sm">Kein Ort hinterlegt.</p>
	{/if}
</SidePanel>
