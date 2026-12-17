<!-- Das Team eines Jahrgangs: suchen, fehlende E-Mails finden, im Seitenpanel bearbeiten. -->
<script lang="ts">
	import { client } from '$lib/api/rumbleClient/client';
	import { act } from '$lib/api/call';
	import type { Group, Person } from '$lib/types';
	import { expectedLocalPart, nameSimilarity } from '$lib/matching';
	import { confirmDialog } from '$lib/utils/dialogs.svelte';
	import { leavePanel } from '$lib/utils/panel';
	import { navigate, useOpen } from '$lib/utils/url.svelte';
	import PageHead from './PageHead.svelte';
	import Segmented from './Segmented.svelte';
	import SidePanel from './SidePanel.svelte';

	let {
		people,
		groups = [],
		eventId,
		canEdit,
		reload
	}: { people: Person[]; groups?: Group[]; eventId: number | null; canEdit: boolean; reload: () => void } = $props();

	let query = $state('');
	let filter = $state<'all' | 'no_email'>('all');
	const withoutEmail = $derived(people.filter((p) => !p.email).length);
	// Ist die letzte Lücke gefüllt, verschwindet der Filter und mit ihm seine Wirkung.
	const onlyMissing = $derived(filter === 'no_email' && withoutEmail > 0);
	const shown = $derived.by(() => {
		const q = query.trim().toLowerCase();
		return people.filter((p) => (!onlyMissing || !p.email) && (!q || p.name.toLowerCase().includes(q) || p.email?.includes(q)));
	});
	const groupsOf = (id: number) =>
		groups
			.filter((g) => g.personIds.includes(id))
			.map((g) => g.name)
			.join(', ');

	// ---- Seitenpanel: person null = neu ----------------------------------------
	let form = $state<{ person: Person | null; name: string; email: string } | null>(null);
	let saving = $state(false);
	// Nur ein Vorschlag auf Knopfdruck - die Adresse entscheidet, wer den Plan sieht.
	const suggestion = $derived.by(() => {
		const local = form ? expectedLocalPart(form.name) : '';
		return local && !form?.email.trim() ? `${local}@dmun.de` : '';
	});
	const dirty = $derived(form != null && !saving && (form.name !== (form.person?.name ?? '') || form.email !== (form.person?.email ?? '')));

	// Einfache Formatprüfung gegen Tippfehler; ein leeres Feld ist gültig.
	const EMAIL_RE = /^[^\s@]+@[^\s@]+\.[^\s@]+$/;
	const emailValid = $derived(!form?.email.trim() || EMAIL_RE.test(form.email.trim()));

	async function open(person: Person | null) {
		if (!(await leavePanel())) return;
		mergeIntoId = null;
		form = { person, name: person?.name ?? '', email: person?.email ?? '' };
		navigate({ offen: person?.id ?? null });
	}

	function close() {
		form = null;
		navigate({ offen: null });
	}
	useOpen(() => (canEdit ? people : []), () => form?.person?.id, open);

	async function save() {
		if (!form?.name.trim() || !eventId || !emailValid || saving) return;
		const { person, name, email } = form;
		const id = eventId;
		const input = { name: name.trim(), email: email.trim() || null };
		saving = true;
		const ok = await act(async () => {
			if (person) await client.mutate.updatePerson({ __args: { id: person.id, ...input } });
			else await client.mutate.createPerson({ __args: { eventId: id, ...input }, id: true });
		});
		if (ok) close();
		saving = false;
		if (ok) reload();
	}

	async function remove(person: Person) {
		if (!(await confirmDialog({ title: `„${person.name}“ löschen?`, text: 'Alle Einteilungen im Ablaufplan gehen dabei verloren.', confirmLabel: 'Löschen', danger: true }))) return;
		if (!(await act(() => client.mutate.deletePerson({ __args: { id: person.id } })))) return;
		close();
		reload();
	}

	// ---- Zusammenführen (doppelt angelegte Person, z.B. Tippfehler im Import) ----
	let mergeIntoId = $state<number | null>(null);
	// Ähnlichste Namen zuerst - der Doppelgänger steht so meist ganz oben.
	const mergeCandidates = $derived.by(() => {
		const source = form?.person;
		if (!source) return [];
		return people
			.filter((p) => p.id !== source.id)
			.map((p) => ({ ...p, score: nameSimilarity(source.name, p.name) }))
			.sort((a, b) => b.score - a.score);
	});

	async function merge(source: Person) {
		const target = people.find((p) => p.id === mergeIntoId);
		if (!target) return;
		if (!(await confirmDialog({ title: `„${source.name}“ in „${target.name}“ zusammenführen?`, text: `Einteilungen und Gruppen gehen auf „${target.name}“ über, „${source.name}“ wird gelöscht.`, confirmLabel: 'Zusammenführen', danger: true }))) return;
		if (!(await act(() => client.mutate.mergePerson({ __args: { id: source.id, intoId: target.id } })))) return;
		close();
		reload();
	}
</script>

<PageHead title="Personen" text="Das Team dieses Jahrgangs. Nur mit hinterlegter E-Mail sieht jemand nach dem Login den eigenen Plan.">
	{#if canEdit}
		<button class="btn btn-primary btn-sm" onclick={() => open(null)} disabled={!eventId}><i class="fa-solid fa-plus" aria-hidden="true"></i> Person</button>
	{/if}
</PageHead>

{#if !eventId}
	<p class="text-base-content/70 text-sm">Wähle zuerst links eine Veranstaltung.</p>
{:else if !people.length}
	<p class="bg-base-200 p-6">Noch keine Personen. {canEdit ? 'Lege sie einzeln an oder importiere einen Masterplan unter „Veranstaltungen & Daten“.' : ''}</p>
{:else}
	<div class="flex flex-col gap-4">
		<div class="flex flex-wrap items-center gap-3">
			<label class="input input-sm w-72 max-w-full">
				<i class="fa-solid fa-magnifying-glass opacity-50" aria-hidden="true"></i>
				<input type="search" placeholder="Name oder E-Mail" aria-label="Personen suchen" bind:value={query} />
			</label>
			{#if withoutEmail}
				<Segmented
					label="Filter"
					bind:value={filter}
					options={[
						{ id: 'all', label: `Alle ${people.length}` },
						{ id: 'no_email', label: `Ohne E-Mail ${withoutEmail}` }
					]}
				/>
			{:else}
				<span class="text-base-content/70 text-sm">{people.length} Personen, alle mit E-Mail</span>
			{/if}
		</div>

		<div class="@container">
		<ul class="border-base-300/70 gap-x-8 border-t @4xl:columns-2">
			{#each shown as p (p.id)}
				{@const on = form?.person?.id === p.id}
				<li class="border-base-300/70 break-inside-avoid border-b">
					<svelte:element
						this={canEdit ? 'button' : 'div'}
						class="relative grid w-full grid-cols-2 gap-x-3 py-1 text-sm leading-5 pointer-coarse:py-2.5 pr-2 pl-3 text-left sm:grid-cols-[minmax(0,1fr)_minmax(0,1.1fr)_minmax(0,0.6fr)] {on ? 'bg-base-200' : ''} {canEdit
							? 'hover:bg-base-200 cursor-pointer'
							: ''}"
						role={canEdit ? 'button' : undefined}
						type={canEdit ? 'button' : undefined}
						onclick={canEdit ? () => open(p) : undefined}
					>
						{#if on}<span aria-hidden="true" class="bg-accent absolute inset-y-1 left-0.5 w-1.5 rounded-full"></span>{/if}
						<span class="truncate font-medium">{p.name}</span>
						{#if p.email}
							<span class="text-base-content/75 truncate">{p.email}</span>
						{:else}
							<span class="text-caution">E-Mail fehlt</span>
						{/if}
						<span class="text-base-content/70 col-span-2 truncate empty:hidden sm:col-span-1">{groupsOf(p.id)}</span>
					</svelte:element>
				</li>
			{:else}
				<li class="text-base-content/70 border-base-300/70 border-b py-6 text-sm">Niemand gefunden.</li>
			{/each}
		</ul>
		</div>
	</div>
{/if}

{#if form}
	{#key form.person?.id}
		<SidePanel title={form.person?.name ?? 'Neue Person'} {dirty} onClose={close}>
			<label class="flex flex-col gap-1">
				<span class="text-sm font-bold">Name</span>
				<input class="input w-full" bind:value={form.name} data-autofocus onkeydown={(e) => e.key === 'Enter' && save()} />
			</label>
			<div class="flex flex-col gap-1">
				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">E-Mail fürs Login</span>
					<input class="input w-full {emailValid ? '' : 'input-error'}" type="email" bind:value={form.email} aria-invalid={!emailValid} onkeydown={(e) => e.key === 'Enter' && save()} />
				</label>
				{#if !emailValid}
					<p class="text-danger text-sm">Das ist keine gültige E-Mail-Adresse.</p>
				{:else if suggestion}
					<p class="text-sm">
						<button type="button" class="btn btn-outline btn-xs" onclick={() => form && (form.email = suggestion)}>{suggestion} übernehmen</button>
					</p>
				{/if}
				<p class="text-base-content/70 text-sm">Wer sich mit genau dieser Adresse anmeldet, sieht den Plan dieser Person. Auch Slack-Nachrichten gehen zuerst an sie.</p>
			</div>

			{#if form.person}
				{@const person = form.person}
				{#if groupsOf(person.id)}
					<p class="text-sm"><strong>Gruppen:</strong> {groupsOf(person.id)}</p>
				{/if}
				{#if mergeCandidates.length}
					<details class="border-base-300 border-t pt-4">
						<summary class="text-primary w-fit cursor-pointer text-sm">Doppelt angelegt? Zusammenführen</summary>
						<div class="mt-3 flex flex-col gap-2">
							<label class="flex flex-col gap-1 text-sm">
								<span>Einteilungen und Gruppen übertragen auf</span>
								<select class="select select-sm w-full" bind:value={mergeIntoId}>
									<option value={null}>Person wählen</option>
									{#each mergeCandidates as c (c.id)}<option value={c.id}>{c.name}{c.email ? ` (${c.email})` : ''}</option>{/each}
								</select>
							</label>
							<button class="btn btn-outline btn-sm self-start" onclick={() => merge(person)} disabled={mergeIntoId == null}>Zusammenführen</button>
						</div>
					</details>
				{/if}
			{/if}

			{#snippet footer()}
				{#if form?.person}<button class="btn btn-ghost btn-sm text-danger" onclick={() => remove(form!.person!)}>Löschen</button>{/if}
				<button class="btn btn-primary ml-auto" onclick={save} disabled={saving || !form?.name.trim() || !emailValid}>{form?.person ? 'Speichern' : 'Anlegen'}</button>
			{/snippet}
		</SidePanel>
	{/key}
{/if}
