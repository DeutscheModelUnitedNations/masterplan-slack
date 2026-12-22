<!-- Seitenkopf: Titel, ein Satz dazu, rechts die wichtigsten Aktionen der Seite. -->
<script lang="ts">
	import type { Snippet } from 'svelte';
	import { HELP } from '#lib/help.ts';
	import { VIEW_PAGE } from '#lib/handbuch.ts';
	import type { View } from '#lib/types.ts';

	let {
		title,
		text,
		live = null,
		help,
		children
	}: {
		title: string;
		text?: string;
		live?: boolean | null;
		/** Ansicht, deren Kurzhilfe (src/lib/help.ts) aufklappbar unter dem Text steht */
		help?: View;
		children?: Snippet;
	} = $props();
	const tips = $derived(help ? HELP[help] : undefined);
</script>

<svelte:head><title>{title} – TMK-Bot</title></svelte:head>

<header class="flex flex-col gap-2">
	<div class="flex flex-wrap items-end justify-between gap-x-6 gap-y-4">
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
	</div>
	{#if tips}
		<!-- Eigene Zeile unter dem Kopf: klappt auf, schiebt die Seite statt sie zu verdecken, und die
		     Aktionen rechts bleiben, wo sie sind. -->
		<details class="group max-w-prose text-sm">
			<summary
				class="text-base-content/70 hover:text-base-content flex w-fit cursor-pointer list-none items-center gap-2 rounded-sm focus-visible:outline-2 focus-visible:outline-offset-2 [&::-webkit-details-marker]:hidden"
			>
				<i
					class="fa-solid fa-chevron-right w-2 text-[0.6rem] transition-transform group-open:rotate-90 motion-reduce:transition-none"
					aria-hidden="true"
				></i>
				<span class="underline decoration-dotted underline-offset-4">So funktioniert's</span>
			</summary>
			<ul
				class="border-accent mt-2 flex list-none flex-col gap-1.5 border-l-4 py-1 pl-4 leading-relaxed"
			>
				{#each tips as tip (tip)}<li>{tip}</li>{/each}
				<li>
					<a class="link" href="/hilfe/{VIEW_PAGE[help!]}" target="_blank" rel="noopener">
						Mehr im Handbuch<i
							class="fa-solid fa-arrow-up-right-from-square ml-1 text-xs"
							aria-hidden="true"
						></i>
					</a>
				</li>
			</ul>
		</details>
	{/if}
</header>
