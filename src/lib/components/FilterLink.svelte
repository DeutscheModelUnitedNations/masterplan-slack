<!--
	Name einer Person, eines Orts oder eines Fahrzeugs als Link: Person und Ort öffnen den Ablaufplan am
	selben Tag, darauf gefiltert, ein Fahrzeug seine Fahrten im Lagebild. Ohne das nötige Recht (und in
	„Mein Plan“) bleibt es Text; das entscheidet die Seite über den Kontext „filter-links“.
-->
<script lang="ts">
	import { getContext, type Snippet } from 'svelte';
	import type { FilterKind } from '#lib/filter.ts';
	import { param } from '#lib/utils/url.svelte.ts';

	let {
		kind,
		id,
		class: extra = '',
		children
	}: {
		kind: Exclude<FilterKind, 'g'>;
		id: number | null;
		class?: string;
		children: Snippet;
	} = $props();

	const allowed = getContext<((kind: FilterKind) => boolean) | undefined>('filter-links');
	const href = $derived.by(() => {
		if (id == null || !allowed?.(kind)) return null;
		const query = new URLSearchParams();
		for (const name of ['event', 'tag']) if (param(name)) query.set(name, param(name)!);
		if (kind === 'f') query.set('ansicht', 'fahrplan');
		query.set('filter', `${kind}${id}`);
		return `/${kind === 'f' ? 'lage' : 'ablauf'}?${query}`;
	});
</script>

{#if href}<a
		{href}
		class="link-hover {extra}"
		title={kind === 'f' ? 'Fahrten im Lagebild' : 'Im Ablaufplan ansehen'}
	>
		{@render children()}
	</a>{:else}{@render children()}{/if}
