<!-- Aushang für den Kühlschrank: der QR-Code führt zur Getränkeliste in „Mein Plan“. Enthält nichts Geheimes. -->
<script lang="ts">
	import { renderSVG } from 'uqr';
	import { page } from '$app/state';

	const event = Number(page.url.searchParams.get('event'));
	const link = `${page.url.origin}/plan?event=${event}&getraenke=1`;
</script>

<svelte:head><title>Aushang Getränkeliste – TMK-Bot</title></svelte:head>

<main
	class="mx-auto flex max-w-xl flex-col items-center gap-8 bg-white p-10 text-center text-black"
>
	<button class="btn btn-primary self-end print:hidden" onclick={() => print()}>Drucken</button>
	<h1 class="text-5xl leading-tight font-bold">Etwas genommen? Strich machen!</h1>
	<div
		class="w-full max-w-sm [&_svg]:h-auto [&_svg]:w-full"
		role="img"
		aria-label="QR-Code zur Getränkeliste"
	>
		<!-- eslint-disable-next-line svelte/no-at-html-tags -- selbst erzeugtes SVG ohne fremden Text -->
		{@html renderSVG(link, { ecc: 'M', border: 2 })}
	</div>
	<p class="text-xl">Code scannen, anmelden, Sorte antippen.</p>
	<p class="text-sm break-all">{link}</p>
</main>
