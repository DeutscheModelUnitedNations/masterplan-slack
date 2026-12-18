<script lang="ts">
	let { data } = $props();

	const MESSAGES: Record<string, string> = {
		'keine-email': 'Der Login-Anbieter hat keine E-Mail-Adresse geliefert.',
		'nicht-bestaetigt': 'Deine E-Mail-Adresse ist beim Login-Anbieter nicht bestätigt.',
		domain: 'Bitte mit deinem DMUN-Konto anmelden.'
	};
</script>

<svelte:head><title>Anmelden – TMK-Bot</title></svelte:head>

<main class="mx-auto flex max-w-md flex-col gap-4 px-6 py-16">
	<h1 class="text-primary text-2xl font-bold">Anmeldung fehlgeschlagen</h1>
	<p>
		{MESSAGES[data.fehler ?? ''] ??
			'Die Anmeldung hat nicht geklappt. Bitte noch einmal versuchen.'}
	</p>
	<a class="btn btn-primary self-start" href="/login?returnTo=/">Erneut anmelden</a>
</main>
