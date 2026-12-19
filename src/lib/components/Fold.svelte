<!--
	Abschnitt zum Auf- und Zuklappen. Merkt sich den Stand im Browser.
-->
<script lang="ts">
	import type { Snippet } from 'svelte';

	let {
		id,
		title,
		count,
		children
	}: { id: string; title: string; count: number; children: Snippet } = $props();

	// svelte-ignore state_referenced_locally
	const key = `lagebild-zu-${id}`;
	const initiallyOpen = localStorage.getItem(key) !== '1';

	function ontoggle(e: Event) {
		if ((e.currentTarget as HTMLDetailsElement).open) localStorage.removeItem(key);
		else localStorage.setItem(key, '1');
	}
</script>

<section aria-label={title}>
	<details {id} class="group/fold scroll-mt-6" open={initiallyOpen} {ontoggle}>
		<summary
			class="section-title hover:bg-base-200/60 flex cursor-pointer list-none items-center gap-3 [&::-webkit-details-marker]:hidden"
		>
			<i
				class="fa-solid fa-chevron-right w-4 text-center text-xs transition-transform group-open/fold:rotate-90 motion-reduce:transition-none"
				aria-hidden="true"
			></i>
			<h2 class="flex-1">{title}</h2>
			<span class="text-base-content/75 text-base font-normal">{count}</span>
		</summary>
		{@render children()}
	</details>
</section>
