<!--
	Karte wie im DMUN-Delegator (PlaceMap): MapLibre GL mit den Vektorkarten von OpenFreeMap,
	hell/dunkel nach dem Theme. Nur über LocationMap laden (nachgeladen, MapLibre ist groß).
-->
<script lang="ts">
	import { setWorkerUrl } from 'maplibre-gl';
	import workerUrl from 'maplibre-gl/dist/maplibre-gl-worker.mjs?worker&url';
	import { DefaultMarker, MapLibre, NavigationControl } from 'svelte-maplibre';
	import { theme } from '$lib/utils/theme.svelte';

	// MapLibre sucht seinen Worker neben dem eigenen Modul; das kopiert Vite nicht mit (sonst bleibt die Karte grau).
	setWorkerUrl(workerUrl);

	let {
		lat,
		lng,
		editable = false,
		onpick
	}: {
		lat: number | null;
		lng: number | null;
		editable?: boolean;
		onpick?: (lat: number, lng: number) => void;
		height?: string;
	} = $props();

	// Frankfurt als neutraler Mittelpunkt, solange keine Koordinate gesetzt ist.
	const has = $derived(lat != null && lng != null && Number.isFinite(lat) && Number.isFinite(lng) && Math.abs(lat) <= 90);
	const center = $derived<[number, number]>(has ? [lng!, lat!] : [8.6821, 50.1109]);
	const style = $derived(
		theme.resolved === 'dark' ? 'https://tiles.openfreemap.org/styles/dark' : 'https://tiles.openfreemap.org/styles/positron'
	);
</script>

<MapLibre
	{style}
	{center}
	zoom={has ? 15 : 5}
	class="rounded-box h-full w-full overflow-hidden"
	cooperativeGestures
	attributionControl={{ compact: true }}
	locale={{
		'CooperativeGesturesHandler.WindowsHelpText': 'Strg + Mausrad zum Zoomen',
		'CooperativeGesturesHandler.MacHelpText': '⌘ + Mausrad zum Zoomen',
		'CooperativeGesturesHandler.MobileHelpText': 'Mit zwei Fingern verschieben',
		'NavigationControl.ZoomIn': 'Vergrößern',
		'NavigationControl.ZoomOut': 'Verkleinern',
		'AttributionControl.ToggleAttribution': 'Quellenangabe ein-/ausblenden'
	}}
	onclick={editable ? (e) => onpick?.(e.lngLat.lat, e.lngLat.lng) : undefined}
>
	<NavigationControl showCompass={false} />
	{#if has}<DefaultMarker lngLat={center} />{/if}
</MapLibre>
