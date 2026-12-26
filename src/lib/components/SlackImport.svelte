<!--
	Import aus Slack: einen Channel wählen, die Mitglieder prüfen, importieren. Neue Personen bekommen
	ihre E-Mail auf @dmun.de umgestellt (der Teil vor dem @ bleibt) und ihr Slack-Konto gleich bestätigt;
	wer schon da ist, bekommt höchstens das Slack-Konto und die Gruppe. Logik: #lib/slackImport.
-->
<script lang="ts">
	import { toast } from 'svelte-sonner';
	import { ask, change } from '#lib/api/raw.ts';
	import { errorMessage } from '#lib/api/call.ts';
	import { DMUN_DOMAIN, type ImportRow, type ImportStatus } from '#lib/slackImport.ts';
	import type { Group, Workspace } from '#lib/types.ts';
	import { leavePanel } from '#lib/utils/panel.ts';
	import SidePanel from './SidePanel.svelte';

	type Channel = { id: string; name: string; private: boolean; members: number | null };

	let {
		eventId,
		workspace,
		groups = [],
		canEditGroups = false,
		onClose,
		onImported
	}: {
		eventId: number;
		workspace: Workspace;
		groups?: Group[];
		canEditGroups?: boolean;
		onClose: () => void;
		onImported: () => void;
	} = $props();

	let channels = $state<Channel[] | null>(null);
	let failed = $state('');
	let query = $state('');
	let channel = $state<Channel | null>(null);
	let rows = $state<ImportRow[] | null>(null);
	let selected = $state(new Set<string>());
	let groupId = $state<number | null>(null);
	let busy = $state(false);

	$effect(() => {
		ask<Channel[]>('slackChannels', { eventId })
			.then((c) => (channels = c))
			.catch((e) => (failed = errorMessage(e)));
	});

	const shown = $derived(
		(channels ?? []).filter((c) =>
			c.name.toLowerCase().includes(query.trim().replace(/^#/, '').toLowerCase())
		)
	);

	async function choose(c: Channel) {
		channel = c;
		rows = null;
		failed = '';
		try {
			const preview = await ask<ImportRow[]>('slackImportPreview', { eventId, channel: c.id });
			if (channel?.id !== c.id) return;
			rows = preview;
			// Vorausgewählt: alle neuen, und wer sicher schon da ist, wenn sich für die Person etwas ändert.
			selected = new Set(
				preview
					.filter((r) => r.status === 'new' || (r.linkSlack && !r.uncertain))
					.map((r) => r.slackId)
			);
		} catch (e) {
			failed = errorMessage(e);
		}
	}

	function back() {
		channel = null;
		rows = null;
		failed = '';
	}

	const SECTIONS: { status: ImportStatus; title: string }[] = [
		{ status: 'new', title: 'Neu' },
		{ status: 'existing', title: 'Schon da' },
		{ status: 'skipped', title: 'Übersprungen' }
	];
	// Bei „schon da“ zuerst, wer sich ändert (Slack-Konto wird gespeichert).
	const of = (status: ImportStatus) =>
		(rows ?? [])
			.filter((r) => r.status === status)
			.sort((a, b) => Number(b.linkSlack) - Number(a.linkSlack));
	const picked = (status: ImportStatus) => of(status).filter((r) => selected.has(r.slackId)).length;
	const nNew = $derived(rows ? picked('new') : 0);
	// Wer schon da und verknüpft ist, ändert sich nur durch eine Gruppe.
	const nChanging = $derived(
		(rows ?? []).filter(
			(r) => r.status === 'existing' && selected.has(r.slackId) && (r.linkSlack || groupId != null)
		).length
	);

	function toggle(id: string) {
		const next = new Set(selected);
		if (!next.delete(id)) next.add(id);
		selected = next;
	}
	function toggleAll(status: ImportStatus) {
		const ids = of(status).map((r) => r.slackId);
		const all = ids.every((id) => selected.has(id));
		const next = new Set(selected);
		for (const id of ids) {
			if (all) next.delete(id);
			else next.add(id);
		}
		selected = next;
	}

	const plural = (n: number, one: string, many: string) => `${n} ${n === 1 ? one : many}`;
	const label = $derived(
		nNew && nChanging
			? `${plural(nNew, 'Person', 'Personen')} importieren, ${nChanging} aktualisieren`
			: nNew
				? `${plural(nNew, 'Person', 'Personen')} importieren`
				: nChanging
					? `${plural(nChanging, 'Person', 'Personen')} aktualisieren`
					: 'Importieren'
	);

	async function run() {
		if (!channel || busy) return;
		busy = true;
		try {
			const r = await change<{ created: number; linked: number; grouped: number }>(
				'importFromSlack',
				{ eventId, channel: channel.id, slackIds: [...selected], groupId }
			);
			const group = groups.find((g) => g.id === groupId)?.name;
			toast.success(
				[
					`${plural(r.created, 'Person', 'Personen')} aus #${channel.name} importiert`,
					r.linked
						? `bei ${plural(r.linked, 'Person', 'Personen')} das Slack-Konto gespeichert`
						: '',
					r.grouped && group ? `${r.grouped} in „${group}“` : ''
				]
					.filter(Boolean)
					.join(', ') + '.'
			);
			onImported();
			onClose();
		} catch (e) {
			toast.error(errorMessage(e));
		} finally {
			busy = false;
		}
	}

	// „max.muster@gmail.com“ → Teil vor dem @ und alte Domain für die Anzeige der Umstellung.
	const split = (email: string) => {
		const at = email.lastIndexOf('@');
		return { local: email.slice(0, at), domain: email.slice(at + 1) };
	};
</script>

<SidePanel
	title="Import aus Slack"
	subtitle="Workspace {workspace}"
	dirty={!busy && !!rows && (nNew > 0 || nChanging > 0)}
	{onClose}
>
	{#if !channel}
		<fieldset class="flex min-h-0 flex-col gap-3">
			<legend class="mb-1 text-sm font-bold">Aus welchem Channel?</legend>
			<p class="text-base-content/70 text-sm">
				Alle Mitglieder werden Personen dieses Jahrgangs, mit ihrem Slack-Konto. Vor dem Import
				siehst du die Liste und kannst Einzelne abwählen.
			</p>
			<label class="input input-sm w-full">
				<i class="ph-bold ph-magnifying-glass opacity-50" aria-hidden="true"></i>
				<input
					type="search"
					placeholder="Channel suchen"
					aria-label="Channel suchen"
					bind:value={query}
					data-autofocus
					onkeydown={(e) => {
						if (e.key === 'Enter' && shown[0]) {
							e.preventDefault();
							choose(shown[0]);
						}
					}}
				/>
			</label>
			{#if failed}
				<p role="alert" class="bg-error/10 text-error px-3 py-2 text-sm">{failed}</p>
			{:else if !channels}
				<p class="text-base-content/70 flex items-center gap-2 text-sm" role="status">
					<span class="loading loading-spinner loading-sm" aria-hidden="true"></span> Channels werden
					geladen …
				</p>
			{:else}
				<ul class="divide-base-content/10 flex flex-col divide-y">
					{#each shown as c (c.id)}
						<li>
							<button
								type="button"
								class="hover:bg-base-200 focus-visible:bg-base-200 flex min-h-10 w-full items-center gap-2 px-2 text-left text-sm"
								onclick={() => choose(c)}
							>
								<i
									class="ph-bold {c.private
										? 'ph-lock-simple'
										: 'ph-hash'} text-base-content/60 w-4"
									aria-hidden="true"
								></i>
								<span class="min-w-0 flex-1 truncate font-medium">
									{c.name}{#if c.private}<span class="sr-only"> (privat)</span>{/if}
								</span>
								{#if c.members != null}<span class="text-base-content/70 shrink-0 tabular-nums">
										{plural(c.members, 'Mitglied', 'Mitglieder')}
									</span>{/if}
							</button>
						</li>
					{:else}
						<li class="text-base-content/70 py-2 text-sm">
							{query
								? `Kein Channel heißt „${query}“.`
								: 'Keine Channels gefunden. Private Channels erscheinen erst, wenn der Bot darin ist.'}
						</li>
					{/each}
				</ul>
			{/if}
		</fieldset>
	{:else}
		<div class="flex items-center justify-between gap-2">
			<p class="min-w-0 truncate font-bold">
				<i
					class="ph-bold {channel.private ? 'ph-lock-simple' : 'ph-hash'} text-base-content/60"
					aria-hidden="true"
				></i>
				{channel.name}
			</p>
			<button type="button" class="link shrink-0 text-sm" onclick={back}> Anderer Channel </button>
		</div>

		{#if failed}
			<p role="alert" class="bg-error/10 text-error px-3 py-2 text-sm">{failed}</p>
		{:else if !rows}
			<p class="text-base-content/70 flex items-center gap-2 text-sm" role="status">
				<span class="loading loading-spinner loading-sm" aria-hidden="true"></span> Mitglieder werden
				geladen …
			</p>
		{:else if !rows.length}
			<p class="bg-base-200 p-4 text-sm">Der Channel hat keine Mitglieder.</p>
		{:else}
			<p class="text-base-content/70 text-sm">
				E-Mails werden auf <strong class="text-base-content">@{DMUN_DOMAIN}</strong> umgestellt, der Teil
				vor dem @ bleibt. Damit melden sich die Personen an und sehen ihren Plan.
			</p>

			{#if canEditGroups && groups.length}
				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">Auch zu einer Gruppe hinzufügen</span>
					<select class="select select-sm w-full" bind:value={groupId}>
						<option value={null}>Keine Gruppe</option>
						{#each groups as g (g.id)}<option value={g.id}>{g.name}</option>{/each}
					</select>
				</label>
			{/if}

			{#each SECTIONS as s (s.status)}
				{@const list = of(s.status)}
				{#if list.length}
					<section class="flex flex-col gap-1" aria-labelledby="slack-import-{s.status}">
						<div class="flex items-baseline justify-between gap-2">
							<h3 id="slack-import-{s.status}" class="text-sm font-bold">
								{s.title}
								<span class="text-base-content/70 font-normal">
									{s.status === 'skipped' ? list.length : `${picked(s.status)} von ${list.length}`}
								</span>
							</h3>
							{#if s.status !== 'skipped' && list.length > 1}
								<button type="button" class="link text-sm" onclick={() => toggleAll(s.status)}>
									{list.every((r) => selected.has(r.slackId)) ? 'Alle abwählen' : 'Alle wählen'}
								</button>
							{/if}
						</div>
						<ul class="divide-base-content/10 flex flex-col divide-y">
							{#each list as r (r.slackId)}
								<li>
									<label
										class="flex min-h-11 items-start gap-2.5 py-1.5 text-sm {s.status === 'skipped'
											? 'text-base-content/70'
											: 'cursor-pointer'}"
									>
										{#if s.status === 'skipped'}
											<span class="w-5 shrink-0" aria-hidden="true"></span>
										{:else}
											<input
												type="checkbox"
												class="checkbox checkbox-sm checkbox-primary mt-0.5"
												checked={selected.has(r.slackId)}
												onchange={() => toggle(r.slackId)}
											/>
										{/if}
										<span class="flex min-w-0 flex-1 flex-col">
											<span class="truncate font-medium">{r.name}</span>
											{#if r.email && r.originalEmail}
												{@const old = split(r.originalEmail)}
												<span class="text-base-content/70 truncate">
													{old.local}@<ins class="text-primary font-medium no-underline">
														{DMUN_DOMAIN}
													</ins>
													<span class="text-xs">statt <del>{old.domain}</del></span>
												</span>
											{:else if r.email}
												<span class="text-base-content/70 truncate">{r.email}</span>
											{/if}
											{#if r.note}<span
													class="text-xs {r.uncertain ? 'text-caution' : 'text-base-content/70'}"
												>
													{r.note}
												</span>{/if}
										</span>
									</label>
								</li>
							{/each}
						</ul>
					</section>
				{/if}
			{/each}
		{/if}
	{/if}

	{#snippet footer()}
		<button class="btn btn-ghost" onclick={leavePanel}>Abbrechen</button>
		<button
			class="btn btn-primary ml-auto"
			onclick={run}
			disabled={busy || !rows || (nNew === 0 && nChanging === 0)}
		>
			{#if busy}<span class="loading loading-spinner loading-sm" aria-hidden="true"></span>{/if}
			{label}
		</button>
	{/snippet}
</SidePanel>
