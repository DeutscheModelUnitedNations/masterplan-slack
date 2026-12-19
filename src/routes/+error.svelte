<!-- Fehlerseite für alles (404 und andere): Agenda und Ping erklären, Links zur App und zum Handbuch.
     Unbekannte Pfade ohne Anmeldung leitet hooks.server.ts vorher zum Login; unter /hilfe kommt sie direkt. -->
<script lang="ts">
	import { page } from '$app/state';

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
		<span aria-hidden="true" class="bg-accent h-2 w-16 rounded-full"></span>
		<p class="text-primary text-7xl font-bold">{page.status}</p>
		<h1 class="text-2xl font-bold">
			{notFound ? 'Diese Seite steht in keinem Plan' : 'Da ist etwas schiefgelaufen'}
		</h1>
	</div>

	<div class="grid w-full grid-cols-2 items-end gap-4 sm:gap-10">
		<figure class="flex flex-col items-center gap-3">
			<blockquote class="bubble">
				{notFound
					? inHelp
						? 'Diese Handbuch-Seite gibt es nicht. Unter „Zum Handbuch“ findest du alle, die es gibt.'
						: 'Ich hab den Masterplan zweimal durchgeblättert. Diese Adresse steht nirgends.'
					: (page.error?.message ?? 'Das hat nicht geklappt.')}
			</blockquote>
			<img
				src="/maskottchen/agenda.webp"
				alt="Agenda, der Pinguin mit Bauhelm und Klemmbrett"
				class="h-40 w-auto sm:h-52"
			/>
			<figcaption class="text-sm font-bold">Agenda</figcaption>
		</figure>
		<figure class="flex flex-col items-center gap-3">
			<blockquote class="bubble">
				{notFound
					? 'Und ich bin jede Strecke abgeflogen. Vielleicht ein Tippfehler im Link?'
					: 'Versuch es gleich noch einmal. Hält es an, sag dem Orga-Team Bescheid.'}
			</blockquote>
			<img
				src="/maskottchen/ping.webp"
				alt="Ping, die Taube mit Briefumschlag"
				class="h-40 w-auto sm:h-52"
			/>
			<figcaption class="text-sm font-bold">Ping</figcaption>
		</figure>
	</div>

	<div class="flex flex-wrap justify-center gap-3">
		<a class="btn btn-primary" href="/">Zur App</a>
		<a class="btn btn-outline" href="/hilfe">Zum Handbuch</a>
	</div>
</main>

<style>
	.bubble {
		position: relative;
		width: 100%;
		padding: 0.75rem 1rem;
		border: 1px solid var(--color-base-300);
		border-radius: 1rem;
		background: var(--color-base-200);
		font-size: 0.95rem;
		line-height: 1.4;
		text-align: center;
	}
	/* Spitze der Sprechblase nach unten zur Figur */
	.bubble::after {
		position: absolute;
		bottom: -0.55rem;
		left: 50%;
		width: 1rem;
		height: 1rem;
		border-right: 1px solid var(--color-base-300);
		border-bottom: 1px solid var(--color-base-300);
		background: var(--color-base-200);
		content: '';
		transform: translateX(-50%) rotate(45deg);
	}
</style>
