<!--
	Veranstaltungen anlegen und pflegen. Jede Veranstaltung hat Marke (Farben, Logo, Slack-Workspace),
	Art (Konferenz, VBT, EPL-WE) und Jahrgang – daraus baut die Seitenleiste ihre Auswahl.
	Ohne eigenen Namen wird er aus diesen drei Angaben gebildet, z.B. „MUN-SH 2027 VBT“.
-->
<script lang="ts">
	import { BRANDS, EVENT_KINDS, type Brand, type Conference, type EventKind } from '$lib/types';

	let {
		conferences,
		selectedId = $bindable(null),
		canEdit,
		canCreate,
		reload
	}: {
		conferences: Conference[];
		selectedId: number | null;
		// canEdit: die gewählte Veranstaltung bearbeiten/löschen; canCreate: neue anlegen (braucht Recht für alle).
		canEdit: boolean;
		canCreate: boolean;
		reload: () => Promise<void>;
	} = $props();

	type Fields = { name: string; brand: Brand | ''; kind: EventKind | ''; year: string };
	const empty = (): Fields => ({ name: '', brand: '', kind: 'konferenz', year: String(new Date().getFullYear() + 1) });

	let draft = $state<Fields>(empty());
	let edit = $state<Fields>(empty());
	let saving = $state(false);
	let error = $state('');

	const selected = $derived(conferences.find((c) => c.id === selectedId) ?? null);
	// Beim Wechsel der Auswahl das Bearbeiten-Formular mit deren Werten füllen.
	$effect(() => {
		const c = selected;
		edit = c
			? { name: c.name, brand: c.brand ?? '', kind: c.kind ?? '', year: c.year ? String(c.year) : '' }
			: empty();
	});

	function autoName(f: Fields): string {
		const brand = BRANDS.find((b) => b.id === f.brand)?.label;
		const kind = EVENT_KINDS.find((k) => k.id === f.kind);
		return [brand, f.year, kind && kind.id !== 'konferenz' ? kind.label : ''].filter(Boolean).join(' ');
	}

	function body(f: Fields) {
		return JSON.stringify({
			name: f.name.trim() || autoName(f),
			brand: f.brand || null,
			kind: f.kind || null,
			year: f.year || null
		});
	}

	async function send(url: string, method: string, payload?: string) {
		saving = true;
		error = '';
		const res = await fetch(url, { method, headers: { 'content-type': 'application/json' }, body: payload });
		saving = false;
		if (!res.ok) {
			error = (await res.json().catch(() => null))?.message ?? 'Speichern fehlgeschlagen.';
			return null;
		}
		return res.json();
	}

	async function addConference() {
		const data = await send('/api/conferences', 'POST', body(draft));
		if (!data) return;
		draft = empty();
		await reload();
		selectedId = data.conference.id;
	}

	async function saveConference() {
		if (selectedId == null) return;
		if (await send(`/api/conferences/${selectedId}`, 'PATCH', body(edit))) await reload();
	}

	async function removeConference() {
		if (selectedId == null) return;
		if (!confirm('Veranstaltung inkl. aller Personen, Tage, Orte und Gruppen wirklich löschen?')) return;
		await send(`/api/conferences/${selectedId}`, 'DELETE');
		selectedId = null;
		await reload();
	}
</script>

{#snippet fieldsFor(f: Fields)}
	<div class="grid gap-3 sm:grid-cols-3">
		<label class="flex flex-col gap-1">
			<span class="text-sm font-bold">Marke</span>
			<select class="select select-bordered select-sm" bind:value={f.brand}>
				<option value="">Keine</option>
				{#each BRANDS as b (b.id)}
					<option value={b.id}>{b.label}</option>
				{/each}
			</select>
		</label>
		<label class="flex flex-col gap-1">
			<span class="text-sm font-bold">Art</span>
			<select class="select select-bordered select-sm" bind:value={f.kind}>
				<option value="">Sonstige</option>
				{#each EVENT_KINDS as k (k.id)}
					<option value={k.id}>{k.long}</option>
				{/each}
			</select>
		</label>
		<label class="flex flex-col gap-1">
			<span class="text-sm font-bold">Jahrgang</span>
			<input class="input input-bordered input-sm" type="number" min="2000" max="2100" bind:value={f.year} />
		</label>
	</div>
	<label class="flex flex-col gap-1">
		<span class="text-sm font-bold">Name</span>
		<input class="input input-bordered input-sm" placeholder={autoName(f) || 'z.B. MUNBW 2027'} bind:value={f.name} />
	</label>
{/snippet}

<div class="grid gap-8 lg:grid-cols-2">
	{#if canEdit || !selected}
	<section class="flex flex-col gap-4">
		<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">Ausgewählte Veranstaltung</h2>
		{#if selected}
			{@render fieldsFor(edit)}
			<div class="flex flex-wrap gap-2">
				<button class="btn btn-primary btn-sm" onclick={saveConference} disabled={saving}>Speichern</button>
				<button class="btn btn-ghost btn-sm text-error" onclick={removeConference} disabled={saving}>
					<i class="fa-solid fa-trash" aria-hidden="true"></i> Löschen
				</button>
			</div>
		{:else}
			<p class="text-base-content/70">Noch keine Veranstaltung angelegt.</p>
		{/if}
	</section>
	{/if}

	{#if canCreate}
	<section class="bg-base-200 flex flex-col gap-4 p-6">
		<h2 class="text-primary text-xl leading-none font-light">Neue Veranstaltung</h2>
		{@render fieldsFor(draft)}
		<button class="btn btn-primary btn-sm self-start" onclick={addConference} disabled={saving || !(draft.name.trim() || autoName(draft))}>
			<i class="fa-solid fa-plus" aria-hidden="true"></i> Anlegen
		</button>
	</section>
	{/if}
</div>

{#if error}
	<div class="alert alert-error" role="alert">{error}</div>
{/if}
