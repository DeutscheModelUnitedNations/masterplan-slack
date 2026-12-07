<!-- Karte zu einem Ort (MapLibre, siehe LocationMapGL); editable: Klick setzt die Koordinate (onpick). -->
<script lang="ts">
	import type { ComponentProps } from 'svelte';
	import type LocationMapGL from './LocationMapGL.svelte';

	let props: ComponentProps<typeof LocationMapGL> = $props();
	const load = () => import('./LocationMapGL.svelte');
</script>

<div style:height={props.height ?? '220px'}>
	{#await load() then { default: Map }}
		<Map {...props} />
	{/await}
</div>
