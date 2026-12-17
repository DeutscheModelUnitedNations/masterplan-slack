<!-- Ein Programmpunkt nur zum Ansehen (Mein Plan, oder Ablaufplan ohne Bearbeitungsrecht): Zeit, Ort mit Karte, Personen. -->
<script lang="ts">
	import type { Snippet } from 'svelte';
	import { fetchRoute, type Route } from '$lib/api/places';
	import { indexLocations, locationCoords, routeUrls } from '$lib/locations';
	import { isShuttle } from '$lib/shuttles';
	import { timeLabel, type Location, type Person, type ScheduleItem } from '$lib/types';
	import LocationMap from './LocationMap.svelte';
	import SidePanel from './SidePanel.svelte';

	let {
		item,
		people = [],
		locations = [],
		onClose,
		shuttle
	}: {
		item: ScheduleItem;
		people?: Person[];
		locations?: Location[];
		onClose: () => void;
		// Fahrt zum Abhaken (Mein Plan); nennt Strecke, Adresse und Personen schon selbst
		shuttle?: Snippet<[ScheduleItem]>;
	} = $props();

	const to = $derived(item.location?.lat != null && item.location.lng != null ? { lat: item.location.lat, lng: item.location.lng } : null);
	const from = $derived(isShuttle(item) && item.fromLocationId != null ? locationCoords(item.fromLocationId, indexLocations(locations)) : null);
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
		item.team?.map((name, id) => ({ id, name, driver: false })) ??
			item.personIds
				.map((id) => ({ id, name: people.find((p) => p.id === id)?.name ?? '', driver: item.driverIds.includes(id) }))
				.filter((p) => p.name)
				.sort((a, b) => Number(b.driver) - Number(a.driver) || a.name.localeCompare(b.name, 'de'))
	);
</script>

<SidePanel title={item.title} subtitle={timeLabel(item) || 'ohne Uhrzeit'} {onClose}>
	{#if item.info || (item.teamInfo && !item.team)}
		<p class="flex gap-2">
			{#if item.info}<span class="badge badge-ghost">Hinweis</span>{/if}
			{#if item.teamInfo && !item.team}<span class="badge badge-ghost">Team-Info</span>{/if}
		</p>
	{/if}

	{@render shuttle?.(item)}

	{#if shuttle ? to : (item.locationLabel ?? item.location)}
		<section class="flex flex-col gap-2">
			<h3 class="text-sm font-bold">{shuttle ? 'Ziel' : isShuttle(item) ? 'Strecke' : 'Ort'}</h3>
			{#if !shuttle}
				<p>{item.locationLabel ?? item.location?.name}</p>
				{#if item.location?.address}<p class="text-base-content/70 text-sm">{item.location.address}</p>{/if}
			{/if}
			{#if to}<LocationMap lat={to.lat} lng={to.lng} height="220px" {from} line={route?.coordinates ?? null} />{/if}
			{#if route}
				<p class="text-sm">
					Fahrtzeit ca. <strong>{Math.max(1, Math.round(route.duration / 60))} Min.</strong>
					({(route.distance / 1000).toLocaleString('de-DE', { maximumFractionDigits: 1 })} km mit dem Auto)
				</p>
			{/if}
			{#if links && !shuttle}
				<p class="flex flex-wrap gap-2">
					<a class="btn btn-outline btn-sm" href={links.google} target="_blank" rel="noopener">Route in Google Maps</a>
					<a class="btn btn-outline btn-sm" href={links.apple} target="_blank" rel="noopener">Route in Apple Karten</a>
				</p>
			{/if}
		</section>
	{/if}

	{#if names.length && !shuttle}
		<section class="flex flex-col gap-2">
			<h3 class="text-sm font-bold">{item.team ? 'Mit dir eingeteilt' : 'Personen'} <span class="text-base-content/70 font-normal">{names.length}</span></h3>
			<ul class="grid grid-cols-2 gap-x-4 gap-y-1 text-sm">
				{#each names as p (p.id)}
					<li class="truncate">{#if p.driver}<i class="fa-solid fa-steering-wheel mr-1" title="Fährt" aria-label="Fährt"></i>{/if}{p.name}</li>
				{/each}
			</ul>
		</section>
	{/if}
	{#if !item.locationLabel && !item.location && !names.length}
		<p class="text-base-content/70 text-sm">Kein Ort hinterlegt.</p>
	{/if}
</SidePanel>
