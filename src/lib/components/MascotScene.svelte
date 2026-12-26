<!-- Seite, auf der es (noch) nichts gibt: erst klar, was los ist, dann Agenda und Ping. Der Knopf blättert nur
     durch ihre Sprüche; Links, die weiterhelfen, kommen als Inhalt davor. -->
<script lang="ts">
	import type { Snippet } from 'svelte';
	import Mascots from './Mascots.svelte';

	let {
		title,
		text,
		lines,
		action,
		icon,
		children
	}: {
		title: string;
		text: string;
		/** Je Klick ein Paar: was Agenda sagt, was Ping sagt */
		lines: [string, string][];
		action: string;
		icon: string;
		children?: Snippet;
	} = $props();
	let clicks = $state(0);
	const line = $derived(lines[clicks % lines.length]);
</script>

<section class="flex max-w-3xl flex-col items-center gap-8 self-center py-6">
	<div class="flex flex-col items-center gap-2 text-center">
		<h2 class="text-2xl font-bold">{title}</h2>
		<p class="text-base-content/75 max-w-prose">{text}</p>
	</div>
	<div class="w-full" aria-live="polite">
		{#key clicks}<div class={clicks ? 'shake' : ''}>
				<Mascots agenda={line[0]} ping={line[1]} />
			</div>{/key}
	</div>
	<div class="flex flex-wrap justify-center gap-3">
		{@render children?.()}
		<button class="btn btn-outline" onclick={() => clicks++}>
			<i class="ph-duotone {icon}" aria-hidden="true"></i>
			{action}
		</button>
	</div>
</section>

<style>
	@media (prefers-reduced-motion: no-preference) {
		.shake {
			animation: shake 0.35s ease-out;
		}
	}
	@keyframes shake {
		20%,
		60% {
			transform: translateX(-5px);
		}
		40%,
		80% {
			transform: translateX(5px);
		}
	}
</style>
