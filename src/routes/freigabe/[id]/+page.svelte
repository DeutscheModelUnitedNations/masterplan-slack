<script lang="ts">
	import { enhance } from '$app/forms';

	let { data } = $props();
	let busy = $state(false);
	const when = (d: Date | string | null) =>
		d
			? new Date(d).toLocaleString('de-DE', {
					timeZone: 'Europe/Berlin',
					day: '2-digit',
					month: '2-digit',
					hour: '2-digit',
					minute: '2-digit'
				})
			: '';
	const STATUS = {
		pending: '',
		approved: 'Freigegeben',
		rejected: 'Abgelehnt',
		expired: 'Abgelaufen'
	} as const;
</script>

<svelte:head><title>Freigabe – TMK-Bot</title></svelte:head>

<main class="mx-auto flex max-w-lg flex-col gap-6 px-6 py-16" data-project={data.project}>
	<header class="flex flex-col gap-2">
		<p class="text-base-content/70 text-sm">
			{data.client} hat am {when(data.createdAt)} angefragt · {data.event}
		</p>
		<h1 class="text-primary text-2xl leading-tight font-bold">{data.summary}</h1>
		{#if data.status === 'pending'}
			<p>
				Das erreicht Leute außerhalb des Teams. Der KI-Assistent kann es nicht selbst auslösen – es
				passiert erst, wenn du es hier freigibst.
			</p>
		{/if}
	</header>

	{#if data.people.length}
		<section class="flex flex-col gap-2" aria-labelledby="people">
			<h2 id="people" class="font-semibold">
				{data.people.length === 1 ? 'Empfänger*in' : `${data.people.length} Empfänger*innen`}
			</h2>
			<ul class="border-accent max-h-72 overflow-y-auto border-l-4 py-1 pl-3 text-sm">
				{#each data.people as name, i (i)}
					<li class="py-0.5">{name}</li>
				{/each}
			</ul>
			<p class="text-base-content/70 text-sm">
				Die Nachrichten entstehen beim Freigeben aus dem aktuellen Ablaufplan.
			</p>
		</section>
	{/if}

	{#if data.status === 'pending'}
		<form
			method="POST"
			class="flex flex-wrap gap-3"
			use:enhance={() => {
				busy = true;
				return async ({ update }) => {
					await update();
					busy = false;
				};
			}}
		>
			<button class="btn btn-primary" formaction="?/approve" disabled={busy}>Freigeben</button>
			<button class="btn btn-ghost" formaction="?/reject" disabled={busy}>Ablehnen</button>
		</form>
		<p class="text-base-content/70 text-sm">Gilt bis {when(data.expiresAt)}.</p>
	{:else}
		<div role="status" class={data.failed ? 'alert alert-error' : 'alert'}>
			<span>
				<strong>{STATUS[data.status]}</strong>
				{#if data.decidedAt}am {when(data.decidedAt)}{/if}
				{#if data.failed}– aber es hat nicht geklappt: {data.failed}{/if}
			</span>
		</div>
		<a class="link" href="/">Zu TMK-Bot</a>
	{/if}
</main>
