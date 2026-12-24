<!-- Karte zu einem Ort (MapLibre, siehe LocationMapGL); editable: Klick setzt die Koordinate (onpick). -->
<script lang="ts">
	import type { ComponentProps } from 'svelte';
	import type LocationMapGL from './LocationMapGL.svelte';

	let props: ComponentProps<typeof LocationMapGL> = $props();
	const load = () => import('./LocationMapGL.svelte');
</script>

<!-- Zeiger hier statt an der Karte: MapLibre hängt dort eigene Klassen an, die eine Änderung löschen würde. -->
<div
	style:height={props.height ?? '220px'}
	class={props.editable ? '[&_.maplibregl-canvas-container]:cursor-crosshair!' : ''}
>
	{#await load() then { default: Map }}
		<Map {...props} />
	{:catch}
		<p class="text-base-content/70 text-sm">Ohne Verbindung gibt es keine Karte.</p>
	{/await}
</div>
