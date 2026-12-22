<!--
	Karte wie im DMUN-Delegator (PlaceMap): MapLibre GL mit den Vektorkarten von OpenFreeMap,
	hell/dunkel nach dem Theme. Nur über LocationMap laden (nachgeladen, MapLibre ist groß).
-->
<script lang="ts">
	import { setWorkerUrl } from 'maplibre-gl';
	import workerUrl from 'maplibre-gl/dist/maplibre-gl-worker.mjs?worker&url';
	import {
		DefaultMarker,
		GeoJSON,
		LineLayer,
		MapLibre,
		Marker,
		NavigationControl
	} from 'svelte-maplibre';
	import { theme } from '#lib/utils/theme.svelte.ts';

	// MapLibre sucht seinen Worker neben dem eigenen Modul; das kopiert Vite nicht mit (sonst bleibt die Karte grau).
	setWorkerUrl(workerUrl);

	let {
		lat,
		lng,
		editable = false,
		onpick,
		from = null,
		line = null
	}: {
		lat: number | null;
		lng: number | null;
		editable?: boolean;
		onpick?: (lat: number, lng: number) => void;
		height?: string;
		// Shuttle: Startpunkt (Kreis) und Route als [lng, lat]; die Ansicht zeigt dann die ganze Strecke.
		from?: { lat: number; lng: number } | null;
		line?: [number, number][] | null;
	} = $props();

	// Frankfurt als neutraler Mittelpunkt, solange keine Koordinate gesetzt ist.
	const has = $derived(
		lat != null &&
			lng != null &&
			Number.isFinite(lat) &&
			Number.isFinite(lng) &&
			Math.abs(lat) <= 90
	);
	const center = $derived<[number, number]>(has ? [lng!, lat!] : [8.6821, 50.1109]);
	const points = $derived<[number, number][]>(
		line?.length ? line : from && has ? [[from.lng, from.lat], center] : []
	);
	const bounds = $derived.by<[[number, number], [number, number]] | undefined>(() => {
		if (points.length < 2) return undefined;
		const lngs = points.map((p) => p[0]);
		const lats = points.map((p) => p[1]);
		return [
			[Math.min(...lngs), Math.min(...lats)],
			[Math.max(...lngs), Math.max(...lats)]
		];
	});
	const style = $derived(
		theme.resolved === 'dark'
			? 'https://tiles.openfreemap.org/styles/dark'
			: 'https://tiles.openfreemap.org/styles/positron'
	);
</script>

<MapLibre
	{style}
	center={bounds ? undefined : center}
	zoom={bounds ? undefined : has ? 15 : 5}
	{bounds}
	fitBoundsOptions={{ padding: 40, maxZoom: 16 }}
	class="rounded-box h-full w-full overflow-hidden"
	attributionControl={{ compact: true }}
	locale={{
		'NavigationControl.ZoomIn': 'Vergrößern',
		'NavigationControl.ZoomOut': 'Verkleinern',
		'AttributionControl.ToggleAttribution': 'Quellenangabe ein-/ausblenden'
	}}
	onclick={editable ? (e) => onpick?.(e.lngLat.lat, e.lngLat.lng) : undefined}
>
	<NavigationControl showCompass={false} />
	{#if line?.length}
		<GeoJSON
			data={{
				type: 'Feature',
				properties: {},
				geometry: { type: 'LineString', coordinates: line }
			}}
		>
			<LineLayer
				layout={{ 'line-cap': 'round', 'line-join': 'round' }}
				paint={{ 'line-color': '#2563eb', 'line-width': 5, 'line-opacity': 0.8 }}
			/>
		</GeoJSON>
	{/if}
	{#if from}
		<Marker lngLat={[from.lng, from.lat]}>
			<span
				class="block h-4 w-4 rounded-full border-[3px] border-white bg-blue-600 shadow"
				title="Start"
			></span>
		</Marker>
	{/if}
	{#if has}<DefaultMarker lngLat={center} />{/if}
</MapLibre>
