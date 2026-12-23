<!-- Striche wie auf dem Zettel am Kühlschrank: vier senkrecht, der fünfte quer darüber. Nur Bild, die Zahl
     steht daneben. Ein neuer Strich wird gezeichnet, schon vorhandene stehen gleich da. -->
<script lang="ts">
	import { onMount } from 'svelte';
	import { prefersReducedMotion } from 'svelte/motion';
	import { draw } from 'svelte/transition';

	let { count }: { count: number } = $props();

	let ready = false;
	onMount(() => void (ready = true));
	// Von Hand gezogen: kein Strich ganz gerade, zwei Bündel nebeneinander nicht gleich
	const BUNDLES = [
		['M6 4 5 29', 'M13 3 13.5 28', 'M20 5 19 30', 'M27 3 27.5 28', 'M1 24 33 8'],
		['M5 3 6 28', 'M12.5 5 12 30', 'M20 3 20.5 28', 'M27.5 4 26 29', 'M1 22 33 10']
	];
	const bundles = $derived(
		Array.from({ length: Math.ceil(count / 5) }, (_, b) =>
			BUNDLES[b % 2].slice(0, Math.min(5, count - b * 5))
		)
	);
</script>

<span class="text-primary flex flex-wrap empty:hidden gap-x-3 gap-y-1" aria-hidden="true">
	{#each bundles as lines, b (b)}
		<svg
			viewBox="0 0 {lines.length < 5 ? lines.length * 7 + 1 : 34} 33"
			class="h-8 w-auto"
			fill="none"
			stroke="currentColor"
		>
			{#each lines as d (d)}
				<path
					{d}
					stroke-width="2.5"
					stroke-linecap="round"
					in:draw|global={{ duration: ready && !prefersReducedMotion.current ? 220 : 0 }}
				/>
			{/each}
		</svg>
	{/each}
</span>
