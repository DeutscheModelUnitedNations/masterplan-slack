<!-- Seitenkopf: Titel, ein Satz dazu, rechts die wichtigsten Aktionen der Seite. -->
<script lang="ts">
	import type { Snippet } from 'svelte';

	let {
		title,
		text,
		live = null,
		children
	}: { title: string; text?: string; live?: boolean | null; children?: Snippet } = $props();
</script>

<svelte:head><title>{title} – TMK-Bot</title></svelte:head>

<header class="flex flex-wrap items-end justify-between gap-x-6 gap-y-4">
	<div class="flex min-w-0 flex-col gap-2">
		<span aria-hidden="true" class="bg-accent h-2 w-16 rounded-full"></span>
		<div class="flex flex-wrap items-baseline gap-x-4">
			<h1 class="text-primary text-3xl leading-tight font-bold">{title}</h1>
			{#if live}
				<span class="text-base-content/70 text-sm" title="Änderungen erscheinen von selbst">
					<i
						class="fa-solid fa-circle text-success mr-1 align-middle text-[0.5rem]"
						aria-hidden="true"
					></i>Live
				</span>
			{/if}
		</div>
		{#if text}<p class="text-base-content/70 max-w-prose text-sm">{text}</p>{/if}
	</div>
	{#if children}<div class="flex flex-wrap items-center gap-2">{@render children()}</div>{/if}
</header>
