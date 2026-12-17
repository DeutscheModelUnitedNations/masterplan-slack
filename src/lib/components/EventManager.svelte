<!--
	Veranstaltungen anlegen und pflegen. Jede Veranstaltung hat Projekt (Farben, Logo, Slack-Workspace),
	Jahrgang und Art (Konferenz, VBT, EPL-WE) – daraus baut die Seitenleiste ihre Auswahl. Ein eigener
	Name ist optional, sonst gilt z.B. „MUN-SH 2027 VBT“. Projekt/Jahr lassen sich nur ändern, solange
	die Veranstaltung die einzige ihres Jahrgangs ist (prüft der Server).
-->
<script lang="ts">
	import { client } from '$lib/api/rumbleClient/client';
	import { errorMessage } from '$lib/api/call';
	import { EVENT_KINDS, PROJECTS, eventLabel, type Event, type EventKind, type Project } from '$lib/types';

	let {
		events,
		selectedId = $bindable(null),
		canEdit,
		canCreate,
		reload
	}: {
		events: Event[];
		selectedId: number | null;
		// canEdit: die gewählte Veranstaltung bearbeiten/löschen; canCreate: neue anlegen (braucht Recht für alle).
		canEdit: boolean;
		canCreate: boolean;
		reload: () => Promise<void>;
	} = $props();

	type Fields = { name: string; project: Project; kind: EventKind; year: string };
	const empty = (): Fields => ({ name: '', project: 'dmun', kind: 'konferenz', year: String(new Date().getFullYear() + 1) });

	let draft = $state<Fields>(empty());
	let edit = $state<Fields>(empty());
	let saving = $state(false);
	let error = $state('');

	const selected = $derived(events.find((e) => e.id === selectedId) ?? null);
	// Beim Wechsel der Auswahl das Bearbeiten-Formular mit deren Werten füllen.
	$effect(() => {
		const e = selected;
		edit = e ? { name: e.name ?? '', project: e.project, kind: e.kind, year: String(e.year) } : empty();
	});

	const autoName = (f: Fields) => eventLabel({ project: f.project, kind: f.kind, year: Number(f.year) || 0, name: null });

	const args = (f: Fields) => ({ name: f.name.trim() || null, project: f.project, kind: f.kind, year: Number(f.year) });

	// Führt eine Änderung aus; bei einem Fehler steht die Meldung des Servers im Formular.
	async function run<T>(action: () => Promise<T>): Promise<T | null> {
		saving = true;
		error = '';
		try {
			return await action();
		} catch (e) {
			error = errorMessage(e, 'Speichern fehlgeschlagen.');
			return null;
		} finally {
			saving = false;
		}
	}

	async function addEvent() {
		const created = await run(() => client.mutate.createEvent({ __args: args(draft), id: true }));
		if (!created) return;
		draft = empty();
		await reload();
		selectedId = created.id;
	}

	async function saveEvent() {
		const id = selectedId;
		if (id == null) return;
		if (await run(async () => (await client.mutate.updateEvent({ __args: { id, ...args(edit) } }), true))) await reload();
	}

	async function removeEvent() {
		const id = selectedId;
		if (id == null || !selected) return;
		if (!confirm(`„${eventLabel(selected)}“ inkl. aller Tage, Orte und Gruppen wirklich löschen? Ist sie die letzte ihres Jahrgangs, verschwinden auch dessen Personen.`)) return;
		if (!(await run(async () => (await client.mutate.deleteEvent({ __args: { id } }), true)))) return;
		selectedId = null;
		await reload();
	}
</script>

{#snippet fieldsFor(f: Fields)}
	<div class="grid gap-3 sm:grid-cols-3">
		<label class="flex flex-col gap-1">
			<span class="text-sm font-bold">Projekt</span>
			<select class="select select-bordered select-sm" bind:value={f.project}>
				{#each PROJECTS as p (p.id)}
					<option value={p.id}>{p.label}</option>
				{/each}
			</select>
		</label>
		<label class="flex flex-col gap-1">
			<span class="text-sm font-bold">Art</span>
			<select class="select select-bordered select-sm" bind:value={f.kind}>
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
		<span class="text-sm font-bold">Eigener Name <span class="font-normal opacity-70">(optional)</span></span>
		<input class="input input-bordered input-sm" placeholder={autoName(f)} bind:value={f.name} />
	</label>
{/snippet}

<div class="grid gap-8 lg:grid-cols-2">
	{#if canEdit || !selected}
	<section class="flex flex-col gap-4">
		<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">Ausgewählte Veranstaltung</h2>
		{#if selected}
			{@render fieldsFor(edit)}
			<div class="flex flex-wrap gap-2">
				<button class="btn btn-primary btn-sm" onclick={saveEvent} disabled={saving}>Speichern</button>
				<button class="btn btn-ghost btn-sm text-error" onclick={removeEvent} disabled={saving}>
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
		<button class="btn btn-primary btn-sm self-start" onclick={addEvent} disabled={saving}>
			<i class="fa-solid fa-plus" aria-hidden="true"></i> Anlegen
		</button>
	</section>
	{/if}
</div>

{#if error}
	<div class="alert alert-error" role="alert">{error}</div>
{/if}
