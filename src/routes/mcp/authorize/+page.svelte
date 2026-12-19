<script lang="ts">
	let { data } = $props();
	const editions = $derived(data.editions ?? []);
</script>

<svelte:head><title>KI-Assistent verbinden – TMK-Bot</title></svelte:head>

<main class="mx-auto flex max-w-md flex-col gap-6 px-6 py-16">
	{#if data.fatal}
		<h1 class="text-primary text-2xl font-bold">Verbindung nicht möglich</h1>
		<p>{data.fatal}</p>
	{:else}
		<header class="flex flex-col gap-2">
			<h1 class="text-primary text-2xl leading-tight font-bold">
				{data.client} mit TMK-Bot verbinden?
			</h1>
			<p>
				Der Assistent arbeitet dann mit deinen Rechten als <strong class="[overflow-wrap:anywhere]">
					{data.email}
				</strong>.
			</p>
		</header>

		{#if editions.length}
			<section class="flex flex-col gap-2" aria-labelledby="editions">
				<h2 id="editions" class="font-semibold">Zugriff auf diese Jahrgänge</h2>
				<ul class="flex flex-col gap-1.5">
					{#each editions as edition (edition.label)}
						<li
							data-project={edition.project}
							class="border-accent border-l-4 px-3 py-1 font-medium"
						>
							{edition.label}
						</li>
					{/each}
				</ul>
			</section>

			<section class="flex flex-col gap-3 text-sm">
				<div>
					<h2 class="mb-1 text-base font-semibold">Der Assistent kann</h2>
					<ul class="list-disc space-y-0.5 pl-5">
						<li>
							Ablaufplan, Personen, Gruppen, Orte und Shuttles lesen und bearbeiten, soweit du es
							darfst
						</li>
						<li>
							Slack-Nachrichten vorbereiten – echt verschickt wird erst, wenn du es in TMK-Bot
							freigibst
						</li>
					</ul>
				</div>
				<div>
					<h2 class="mb-1 text-base font-semibold">Der Assistent sieht nie</h2>
					<ul class="list-disc space-y-0.5 pl-5">
						<li>E-Mail-Adressen und Slack-IDs</li>
						<li>volle Nachnamen – nur den Anfangsbuchstaben</li>
					</ul>
				</div>
			</section>

			<form method="POST" class="flex flex-col gap-3">
				<div class="flex flex-wrap gap-2">
					<button class="btn btn-primary" name="decision" value="allow">Verbinden</button>
					<button class="btn btn-ghost" name="decision" value="deny">Abbrechen</button>
				</div>
				<p class="text-base-content/70 text-sm">
					Danach geht es zurück zu {data.returnHost}. Trennen kannst du die Verbindung jederzeit
					unter <a class="link" href="/ki-zugang">KI-Zugang</a>.
				</p>
			</form>
		{:else}
			<p>
				Du darfst in keinem Jahrgang einen KI-Assistenten nutzen. Wer bei euch Rollen verwaltet,
				kann dir eine Rolle mit „KI-Assistent: nutzen“ geben.
			</p>
			<form method="POST">
				<button class="btn" name="decision" value="deny">Zurück zu {data.returnHost}</button>
			</form>
		{/if}
	{/if}
</main>
