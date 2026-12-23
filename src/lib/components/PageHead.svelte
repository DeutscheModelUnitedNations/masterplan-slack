<!-- Seitenkopf: Titel, ein Satz dazu, rechts die wichtigsten Aktionen der Seite. -->
<script lang="ts">
	import { onMount, type Snippet } from 'svelte';
	import { HELP } from '#lib/help.ts';
	import { VIEW_PAGE } from '#lib/handbuch.ts';
	import { offersTour, rememberTour, startTour } from '#lib/tour.ts';
	import type { View } from '#lib/types.ts';

	let {
		title,
		text,
		note,
		live = null,
		help,
		children
	}: {
		title: string;
		/** Wofür die Seite da ist; steht mit der Kurzhilfe hinter dem „?“ */
		text?: string;
		/** Immer sichtbar, z. B. wessen Plan das ist */
		note?: string;
		live?: boolean | null;
		/** Ansicht, deren Kurzhilfe (src/lib/help.ts) hinter dem „?“ steht */
		help?: View;
		children?: Snippet;
	} = $props();
	const tips = $derived(help ? HELP[help] : undefined);
	let offer = $state(false);
	let open = $state(false);
	const helpId = $props.id();
	onMount(() => (offer = help != null && offersTour(help)));
	function tour() {
		offer = false;
		startTour(help!);
	}
</script>

<svelte:head><title>{title} – TMK-Bot</title></svelte:head>

<header class="flex flex-col gap-3">
	<div class="flex flex-wrap items-center justify-between gap-x-6 gap-y-3">
		<div class="flex min-w-0 flex-wrap items-center gap-x-3 gap-y-1">
			<h1 class="text-3xl leading-tight font-bold">{title}</h1>
			{#if tips}
				<button
					type="button"
					class="btn btn-ghost btn-sm btn-square"
					aria-expanded={open}
					aria-controls={helpId}
					aria-label="So funktioniert's"
					title="So funktioniert's"
					onclick={() => (open = !open)}
				>
					<i class="{open ? 'ph-fill' : 'ph-bold'} ph-question text-lg" aria-hidden="true"></i>
				</button>
			{/if}
			{#if live}
				<span class="text-base-content/70 text-sm" title="Änderungen erscheinen von selbst">
					<i
						class="ph-fill ph-circle text-success mr-1 align-middle text-[0.5rem]"
						aria-hidden="true"
					></i>Live
				</span>
			{/if}
		</div>
		{#if children}<div class="flex flex-wrap items-center gap-2" data-tour="aktionen">
				{@render children()}
			</div>{/if}
	</div>
	{#if note}<p class="text-base-content/70 max-w-prose text-sm">{note}</p>{/if}
	{#if text && !tips}<p class="text-base-content/70 max-w-prose text-sm">{text}</p>{/if}
	{#if tips}
		<!-- Schiebt die Seite, statt sie zu verdecken -->
		<div
			id={helpId}
			hidden={!open}
			class="border-base-300 max-w-prose border-l-4 py-1 pl-4 text-sm leading-relaxed"
		>
			{#if text}<p class="mb-2 font-bold">{text}</p>{/if}
			<ul class="flex list-none flex-col gap-1.5">
				{#each tips as tip (tip.text)}<li>{tip.text}</li>{/each}
				<li class="flex flex-wrap gap-x-4 gap-y-1">
					<button type="button" class="link" onclick={tour}>Rundgang starten</button>
					<a class="link" href="/hilfe/{VIEW_PAGE[help!]}" target="_blank" rel="noopener">
						Mehr im Handbuch<i class="ph-bold ph-arrow-square-out ml-1 text-xs" aria-hidden="true"
						></i>
					</a>
				</li>
			</ul>
		</div>
		{#if offer}
			<div class="bg-base-200 flex w-fit flex-wrap items-center gap-3 px-4 py-2.5 text-sm">
				<span>Neu hier? Ein kurzer Rundgang erklärt diese Ansicht.</span>
				<button type="button" class="btn btn-outline btn-sm" onclick={tour}>
					Rundgang starten
				</button>
				<button
					type="button"
					class="btn btn-ghost btn-sm"
					onclick={() => {
						offer = false;
						rememberTour('alle');
					}}
				>
					Nein danke
				</button>
			</div>
		{/if}
	{/if}
</header>
