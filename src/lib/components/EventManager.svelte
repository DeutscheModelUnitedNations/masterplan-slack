<!--
	Veranstaltungen anlegen und pflegen, nach Jahrgang gruppiert. Jede Veranstaltung hat Projekt (Farben, Logo, Slack-Workspace),
	Jahrgang und Art (Konferenz, VBT, EPL-WE) – daraus baut die Seitenleiste ihre Auswahl. Ein eigener
	Name ist optional, sonst gilt z. B. „MUN-SH 2027 VBT“. Projekt/Jahr lassen sich nur ändern, solange
	die Veranstaltung die einzige ihres Jahrgangs ist (prüft der Server).
-->
<script lang="ts">
	import { client } from '#lib/api/rumbleClient/client.ts';
	import { errorMessage } from '#lib/api/call.ts';
	import { fetchDays } from '#lib/api/schedule.ts';
	import {
		EVENT_KINDS,
		PROJECTS,
		editionLabel,
		eventLabel,
		type Event,
		type EventKind,
		type Project
	} from '#lib/types.ts';
	import { confirmDialog } from '#lib/utils/dialogs.svelte.ts';
	import { leavePanel } from '#lib/utils/panel.ts';
	import { navigate, useOpen } from '#lib/utils/url.svelte.ts';
	import SidePanel from './SidePanel.svelte';

	let {
		events,
		selectedId = $bindable(null),
		canEdit,
		canCreate,
		reload
	}: {
		events: Event[];
		selectedId: number | null;
		canEdit: (eventId: number) => boolean;
		// neue anlegen (braucht das Recht für alle Veranstaltungen)
		canCreate: boolean;
		reload: () => Promise<void>;
	} = $props();

	const editions = $derived([...Map.groupBy(events, (e) => e.editionId).values()]);
	const kindName = (e: Event) => EVENT_KINDS.find((k) => k.id === e.kind)?.long ?? e.kind;

	// ---- Seitenpanel: event null = neu, copyFrom = Kopie davon --------------------
	type Form = {
		event: Event | null;
		copyFrom?: Event;
		// Kopie: erster Tag alt (fürs Verschieben) und neu, Personen mitnehmen
		firstDay?: string | null;
		newFirstDay?: string;
		withPeople?: boolean;
		name: string;
		project: Project;
		kind: EventKind;
		year: string;
	};
	let form = $state<Form | null>(null);
	let clean = '';
	let saving = $state(false);
	let error = $state('');
	const snapshot = (f: Form) =>
		JSON.stringify([f.name, f.project, f.kind, String(f.year), f.newFirstDay, f.withPeople]);
	const dirty = $derived(form != null && !saving && snapshot(form) !== clean);

	async function open(event: Event | null) {
		if (!(await leavePanel())) return;
		const current = events.find((e) => e.id === selectedId);
		form = event
			? {
					event,
					name: event.name ?? '',
					project: event.project,
					kind: event.kind,
					year: String(event.year)
				}
			: {
					event: null,
					name: '',
					project: current?.project ?? 'dmun',
					kind: 'konferenz',
					year: String(current?.year ?? new Date().getFullYear() + 1)
				};
		clean = snapshot(form);
		navigate({ offen: event?.id ?? null });
		error = '';
	}

	// Kopie: Vorschlag ein Jahr später, gleicher Wochentag (52 Wochen), Name ohne Jahreszahl-Übernahme.
	async function openCopy(source: Event) {
		if (!(await leavePanel())) return;
		const days = await fetchDays(source.id);
		const firstDay = days.map((d) => d.date).find(Boolean) ?? null;
		const next = firstDay ? new Date(`${firstDay}T00:00:00Z`) : null;
		next?.setUTCDate(next.getUTCDate() + 364);
		form = {
			event: null,
			copyFrom: source,
			firstDay,
			newFirstDay: next?.toISOString().slice(0, 10) ?? '',
			withPeople: false,
			name: '',
			project: source.project,
			kind: source.kind,
			year: String(source.year + 1)
		};
		clean = snapshot(form);
		error = '';
	}
	const sameEdition = $derived(
		!!form?.copyFrom &&
			form.copyFrom.project === form.project &&
			form.copyFrom.year === Number(form.year)
	);

	function close() {
		form = null;
		navigate({ offen: null });
	}
	useOpen(
		() => events.filter((e) => canEdit(e.id)),
		() => form?.event?.id,
		open
	);

	// Führt eine Änderung aus; bei einem Fehler steht die Meldung des Servers im Panel.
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

	async function save() {
		if (!form || saving) return;
		const mine = form;
		const { event } = form;
		const args = {
			name: form.name.trim() || null,
			project: form.project,
			kind: form.kind,
			year: Number(form.year)
		};
		const id = await run(async () => {
			if (form?.copyFrom) {
				const shift =
					form.firstDay && form.newFirstDay
						? Math.round((Date.parse(form.newFirstDay) - Date.parse(form.firstDay)) / 86_400_000)
						: 0;
				const copy = await client.mutate.copyEvent({
					__args: {
						sourceId: form.copyFrom.id,
						days: shift,
						withPeople: !!form.withPeople,
						...args
					},
					id: true
				});
				return copy.id;
			}
			if (!event) return (await client.mutate.createEvent({ __args: args, id: true })).id;
			await client.mutate.updateEvent({ __args: { id: event.id, ...args } });
			return event.id;
		});
		if (id == null) return;
		if (form === mine) close();
		await reload();
		if (!event) selectedId = id;
	}

	async function remove(event: Event) {
		if (
			!(await confirmDialog({
				title: `„${eventLabel(event)}“ endgültig löschen?`,
				text: 'Weg sind dann alle Tage, Programmpunkte, Fahrzeuge und Getränkestriche, dazu Orte und Gruppen, die in keiner anderen Veranstaltung sichtbar sind. Ist es die letzte ihres Jahrgangs, auch dessen Personen und zugewiesene Rollen. Das lässt sich nicht rückgängig machen, auch nicht über den Papierkorb.',
				mustType: eventLabel(event),
				confirmLabel: 'Endgültig löschen',
				danger: true
			}))
		)
			return;
		if (
			!(await run(
				async () => (await client.mutate.deleteEvent({ __args: { id: event.id } }), true)
			))
		)
			return;
		close();
		if (selectedId === event.id) selectedId = null;
		await reload();
	}
</script>

<section class="flex flex-col gap-4">
	<div class="border-base-300 flex items-center justify-between gap-4 border-b pb-3">
		<h2 class="text-xl leading-none font-light">Veranstaltungen</h2>
		{#if canCreate}
			<button
				class="btn btn-sm {events.length ? 'btn-outline' : 'btn-primary'}"
				onclick={() => open(null)}
			>
				<i class="ph-bold ph-plus" aria-hidden="true"></i> Veranstaltung
			</button>
		{/if}
	</div>
	{#if !events.length}
		<p class="bg-base-200 p-6">
			Noch keine Veranstaltung. {canCreate
				? 'Lege die erste an, danach kannst du einen Masterplan importieren.'
				: ''}
		</p>
	{/if}
	<div class="grid gap-x-10 gap-y-5 sm:grid-cols-2 2xl:grid-cols-3">
		{#each editions as list (list[0].editionId)}
			<div data-project={list[0].project} class="flex flex-col">
				<h3 class="mb-1 flex items-center gap-2 font-bold">
					{editionLabel(list[0])}
				</h3>
				<ul>
					{#each list as e (e.id)}
						<li
							class="border-base-300/70 flex min-h-10 flex-wrap items-center gap-x-3 border-b {form
								?.event?.id === e.id
								? 'bg-base-200'
								: ''}"
						>
							<span class="min-w-24 flex-1 truncate">{e.name?.trim() || kindName(e)}</span>
							{#if e.id === selectedId}
								<span class="text-base-content/70 text-sm">ausgewählt</span>
							{:else}
								<button
									class="btn btn-ghost btn-xs"
									onclick={async () => (await leavePanel()) && (selectedId = e.id)}
									aria-label="{eventLabel(e)} auswählen"
								>
									Auswählen
								</button>
							{/if}
							{#if canCreate}<button
									class="btn btn-ghost btn-xs"
									onclick={() => openCopy(e)}
									aria-label="{eventLabel(e)} kopieren"
								>
									Kopieren
								</button>{/if}
							{#if canEdit(e.id)}<button
									class="btn btn-ghost btn-xs"
									onclick={() => open(e)}
									aria-label="{eventLabel(e)} bearbeiten"
								>
									Bearbeiten
								</button>{/if}
						</li>
					{/each}
				</ul>
			</div>
		{/each}
	</div>
</section>

{#if form}
	{#key form.event?.id ?? form.copyFrom?.id}
		<SidePanel
			title={form.event
				? eventLabel(form.event)
				: form.copyFrom
					? `Kopie von ${eventLabel(form.copyFrom)}`
					: 'Neue Veranstaltung'}
			{dirty}
			onClose={close}
		>
			{#if error}<p class="bg-error/15 px-4 py-3 text-sm" role="alert">{error}</p>{/if}
			<label class="flex flex-col gap-1">
				<span class="text-sm font-bold">Projekt</span>
				<select class="select w-full" bind:value={form.project}>
					{#each PROJECTS as p (p.id)}<option value={p.id}>{p.label}</option>{/each}
				</select>
				<span class="text-base-content/70 text-sm">Bestimmt Farbe, Logo und Slack-Workspace.</span>
			</label>
			<div class="grid grid-cols-[2fr_1fr] gap-3">
				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">Art</span>
					<select class="select w-full" bind:value={form.kind}>
						{#each EVENT_KINDS as k (k.id)}<option value={k.id}>{k.long}</option>{/each}
					</select>
				</label>
				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">Jahr</span>
					<input class="input w-full" type="number" min="2000" max="2100" bind:value={form.year} />
				</label>
			</div>
			<label class="flex flex-col gap-1">
				<span class="text-sm font-bold">
					Eigener Name <span class="text-base-content/70 font-normal">(optional)</span>
				</span>
				<input
					class="input w-full"
					placeholder={eventLabel({
						project: form.project,
						kind: form.kind,
						year: Number(form.year) || 0,
						name: null
					})}
					bind:value={form.name}
				/>
			</label>
			{#if form.copyFrom}
				<p class="text-base-content/70 text-sm">
					Kopiert werden Tage, Programmpunkte, Fahrzeuge, Orte und Gruppen. Orte und Gruppen, die in
					der neuen Veranstaltung schon sichtbar sind, werden weiterbenutzt.
				</p>
				{#if form.firstDay}
					<label class="flex flex-col gap-1">
						<span class="text-sm font-bold">Erster Tag</span>
						<input class="input w-full" type="date" bind:value={form.newFirstDay} required />
						<span class="text-base-content/70 text-sm">
							Bisher {new Date(`${form.firstDay}T00:00:00Z`).toLocaleDateString('de-DE', {
								weekday: 'short',
								day: '2-digit',
								month: '2-digit',
								year: 'numeric',
								timeZone: 'UTC'
							})}. Alle Tage und die Verfügbarkeit der Fahrzeuge verschieben sich um denselben
							Abstand.
						</span>
					</label>
				{/if}
				<label class="flex items-start gap-3">
					<input type="checkbox" class="toggle toggle-sm mt-0.5" bind:checked={form.withPeople} />
					<span class="flex flex-col gap-0.5">
						<span class="text-sm font-bold">Personen mitkopieren</span>
						<span class="text-base-content/70 text-sm">
							{sameEdition
								? 'Gleicher Jahrgang: dieselben Personen, mit Einteilungen, Gruppen und Startorten, aber ohne Anwesenheit.'
								: 'Neuer Jahrgang: nur die Namen, ohne E-Mail, Anwesenheit und Slack-Konto – mit Einteilungen, Gruppen und Startorten.'}
						</span>
					</span>
				</label>
			{/if}
			{#if form.event}
				<p class="text-base-content/70 text-sm">
					Projekt und Jahr lassen sich nur ändern, solange die Veranstaltung die einzige ihres
					Jahrgangs ist.
				</p>
			{/if}
			{#snippet footer()}
				{#if form?.event}<button
						class="btn btn-ghost btn-sm text-danger"
						onclick={() => remove(form!.event!)}
						disabled={saving}
					>
						Veranstaltung löschen
					</button>{/if}
				<button
					class="btn btn-primary ml-auto"
					onclick={save}
					disabled={saving || (!!form?.firstDay && !form?.newFirstDay)}
				>
					{form?.event ? 'Speichern' : form?.copyFrom ? 'Kopie anlegen' : 'Anlegen'}
				</button>
			{/snippet}
		</SidePanel>
	{/key}
{/if}
