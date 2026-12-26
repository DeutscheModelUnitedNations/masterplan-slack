<!-- Leiste am unteren Rand auf Handy und Tablet: die Ansichten für unterwegs. Alles andere steht im Menü. -->
<script lang="ts">
	import type { View } from '#lib/types.ts';
	import { carried } from '#lib/utils/url.svelte.ts';

	let { view, visibleViews }: { view: View; visibleViews: View[] } = $props();

	const ITEMS: { id: View; label: string; icon: string }[] = [
		{ id: 'plan', label: 'Mein Plan', icon: 'ph-user' },
		{ id: 'ablauf', label: 'Ablaufplan', icon: 'ph-calendar-dots' },
		{ id: 'lage', label: 'Lagebild', icon: 'ph-van' },
		{ id: 'meine-getraenke', label: 'Getränke', icon: 'ph-beer-bottle' }
	];
	const items = $derived(ITEMS.filter((i) => visibleViews.includes(i.id)));
</script>

<nav
	data-theme="dark"
	aria-label="Schnellzugriff"
	class="border-base-300 bg-base-100 text-base-content sticky border-t bottom-0 z-20 flex lg:hidden"
>
	{#each items as item (item.id)}
		{@const active = item.id === view}
		<a
			href="/{item.id}{carried()}"
			aria-current={active ? 'page' : undefined}
			class="relative flex h-16 min-w-0 flex-1 flex-col items-center justify-center gap-1 text-xs {active
				? 'font-bold'
				: 'opacity-85'}"
		>
			{#if active}<span aria-hidden="true" class="bg-accent absolute top-0 h-1.5 w-8 rounded-b-full"
				></span>{/if}
			<i class="{active ? 'ph-fill' : 'ph-duotone'} {item.icon} text-xl" aria-hidden="true"></i>
			<span class="max-w-full truncate px-1">{item.label}</span>
		</a>
	{/each}
</nav>
