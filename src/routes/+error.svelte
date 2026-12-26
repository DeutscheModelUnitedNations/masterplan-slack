<!-- Fehlerseite für alles (404 und andere): Agenda und Ping erklären, Links zur App und zum Handbuch.
     Unbekannte Pfade ohne Anmeldung leitet hooks.server.ts vorher zum Login; unter /hilfe kommt sie direkt. -->
<script lang="ts">
	import { page } from '$app/state';
	import Mascots from '#lib/components/Mascots.svelte';

	const notFound = $derived(page.status === 404);
	const inHelp = $derived(page.url.pathname.startsWith('/hilfe'));
</script>

<svelte:head>
	<title>{notFound ? 'Nicht gefunden' : 'Fehler'} – TMK-Bot</title>
</svelte:head>

<main
	class="mx-auto flex min-h-screen max-w-3xl flex-col items-center justify-center gap-8 px-6 py-12"
>
	<div class="flex flex-col items-center gap-2 text-center">
		<p class="text-primary text-7xl font-bold">{page.status}</p>
		<h1 class="text-2xl font-bold">
			{notFound ? 'Diese Seite steht in keinem Plan' : 'Da ist etwas schiefgelaufen'}
		</h1>
	</div>

	<Mascots
		agenda={notFound
			? inHelp
				? 'Diese Handbuch-Seite gibt es nicht. Unter „Zum Handbuch“ findest du alle, die es gibt.'
				: 'Ich hab den Masterplan zweimal durchgeblättert. Diese Adresse steht nirgends.'
			: (page.error?.message ?? 'Das hat nicht geklappt.')}
		ping={notFound
			? 'Und ich bin jede Strecke abgeflogen. Vielleicht ein Tippfehler im Link?'
			: 'Versuch es gleich noch einmal. Hält es an, sag dem Orga-Team Bescheid.'}
	/>

	<div class="flex flex-wrap justify-center gap-3">
		<a class="btn btn-primary" href="/">Zur App</a>
		<a class="btn btn-outline" href="/hilfe">Zum Handbuch</a>
	</div>
</main>
