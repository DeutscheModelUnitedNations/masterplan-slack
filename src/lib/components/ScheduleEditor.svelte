<script lang="ts">
	import { untrack } from 'svelte';
	import type { Group, Location, Person, ScheduleDay, ScheduleItem } from '$lib/types';
	import ItemModal from './ItemModal.svelte';
	import ScheduleCalendar from './ScheduleCalendar.svelte';
	import DayTabs from './DayTabs.svelte';
	import { pickInitialDay } from '$lib/utils/dates';
	import { PLANNING_KINDS, type Warning } from '$lib/positions';
	import { toISODate } from '$lib/utils/dates';
	import { client } from '$lib/api/rumbleClient/client';
	import { act } from '$lib/api/call';
	import { fetchDays, fetchItems } from '$lib/api/schedule';

	let {
		people,
		locations,
		groups,
		eventId,
		selectedDayId = $bindable(null),
		refreshKey = 0,
		canEdit,
		canSeeWarnings = false
	}: {
		people: Person[];
		locations: Location[];
		groups: Group[];
		eventId: number | null;
		selectedDayId: number | null;
		// Hochzaehlen, um Tage/Punkte neu zu laden (z.B. nach einem Import).
		refreshKey?: number;
		canEdit: boolean;
		// shuttles.read: Planungswarnungen aus dem Lagebild (Shuttles passen nicht zum Plan)
		canSeeWarnings?: boolean;
	} = $props();

	let days = $state<ScheduleDay[]>([]);
	let items = $state<ScheduleItem[]>([]);
	let newDayLabel = $state('');
	let newDayDate = $state('');
	let loadingItems = $state(false);

	async function loadDays() {
		const id = eventId;
		const rows = id ? await fetchDays(id) : [];
		if (id !== eventId) return;
		days = rows;
		if (selectedDayId != null && !days.some((d) => d.id === selectedDayId)) selectedDayId = null;
		if (selectedDayId == null && days.length > 0) selectedDayId = pickInitialDay(days)!.id;
	}

	// Beim Nachladen desselben Tages bleibt der Plan stehen; es zählt nur die zuletzt gestartete Abfrage.
	let loadedDayId: number | null = null;
	let request = 0;
	async function loadItems() {
		const dayId = selectedDayId;
		const mine = ++request;
		if (!dayId) {
			items = [];
			loadedDayId = null;
			return;
		}
		loadingItems = dayId !== loadedDayId;
		const rows = await fetchItems(dayId, locations);
		if (mine !== request) return;
		items = rows;
		loadedDayId = dayId;
		loadingItems = false;
		loadWarnings();
	}

	let warnings = $state<Warning[]>([]);
	// Tagesbeginn je Person und Shuttles des Tages (aus dem Lagebild) für den Hinweis an jeder Person.
	let plan = $state<{ starts: Map<number, number | null>; shuttles: ScheduleItem[] } | null>(null);
	async function loadWarnings() {
		const dayId = selectedDayId;
		if (!canSeeWarnings || !dayId) {
			plan = null;
			return (warnings = []);
		}
		const now = new Date();
		const lage = (await client.query.lagebild({
			__args: { dayId, today: toISODate(now), minutes: now.getHours() * 60 + now.getMinutes() }
		} as never)) as unknown as {
			warnings: (Warning & { muted: boolean })[];
			starts: { personId: number; locationId: number | null }[];
			shuttles: ScheduleItem[];
		};
		if (dayId !== selectedDayId) return;
		warnings = lage.warnings.filter((w) => !w.muted && PLANNING_KINDS.includes(w.kind));
		plan = { starts: new Map(lage.starts.map((s) => [s.personId, s.locationId])), shuttles: lage.shuttles };
	}

	$effect(() => {
		eventId;
		selectedDayId = null;
		days = [];
		loadDays();
	});
	$effect(() => {
		selectedDayId;
		refreshKey;
		loadItems();
	});
	// Import o.ae.: Tage neu laden, Auswahl aber behalten, falls der Tag noch existiert.
	let initialRefresh = true;
	$effect(() => {
		refreshKey;
		if (initialRefresh) {
			initialRefresh = false;
			return;
		}
		untrack(loadDays);
	});

	let selectedDay = $derived(days.find((d) => d.id === selectedDayId) ?? null);

	async function addDay() {
		if (!newDayLabel.trim() || !eventId) return;
		const day = await client.mutate.createDay({ __args: { eventId, label: newDayLabel.trim(), date: newDayDate || null }, id: true });
		newDayLabel = '';
		newDayDate = '';
		await loadDays();
		selectedDayId = day.id;
	}

	async function removeDay(id: number) {
		if (!confirm('Tag inkl. aller Programmpunkte wirklich löschen?')) return;
		await client.mutate.deleteDay({ __args: { id } });
		if (selectedDayId === id) selectedDayId = null;
		await loadDays();
	}

	async function togglePlanning(day: ScheduleDay) {
		await act(() => client.mutate.setDayPlanning({ __args: { id: day.id, planning: !day.planning } }));
		await loadDays();
	}

	// ---- Tag bearbeiten (Name + Datum) --------------------------------------
	let showDayModal = $state(false);
	let editDayLabel = $state('');
	let editDayDate = $state('');

	function openEditDay() {
		if (!selectedDay) return;
		editDayLabel = selectedDay.label;
		editDayDate = selectedDay.date ?? '';
		showDayModal = true;
	}

	async function saveDay() {
		if (!selectedDay || !editDayLabel.trim()) return;
		await client.mutate.updateDay({ __args: { id: selectedDay.id, label: editDayLabel.trim(), date: editDayDate || null } });
		showDayModal = false;
		await loadDays();
	}

	// ---- Programmpunkt-Dialog (ItemModal) -------------------------------------
	let showItemModal = $state(false);
	let editingItem = $state<ScheduleItem | null>(null);
	// Der Tag beim Öffnen: löscht ihn jemand anderes, springt die Auswahl um, der Dialog nicht.
	let itemDayId = $state<number | null>(null);
	function openNewItem() {
		editingItem = null;
		itemDayId = selectedDayId;
		showItemModal = true;
	}
	function openEditItem(item: ScheduleItem) {
		editingItem = item;
		itemDayId = item.dayId;
		showItemModal = true;
	}

	async function removeItem(id: number) {
		if (!confirm('Programmpunkt wirklich löschen?')) return;
		await act(() => client.mutate.deleteItem({ __args: { id } }));
		await loadItems();
	}
</script>

<div class="flex flex-col">
	<div class="flex flex-col gap-4">

		{#if !eventId}
			<p class="text-sm text-base-content/60">Erst eine Veranstaltung auswählen.</p>
		{:else}
			<DayTabs {days} bind:selectedId={selectedDayId} />

			{#if canEdit}
			<div class="flex flex-wrap items-center gap-2">
				{#if selectedDay}
					<button class="btn btn-ghost btn-sm" onclick={openEditDay}>
						<i class="fa-solid fa-pen"></i> Tag bearbeiten
					</button>
					<button class="btn btn-ghost btn-sm" onclick={() => togglePlanning(selectedDay!)}>
						<i class="fa-solid {selectedDay.planning ? 'fa-eye' : 'fa-eye-slash'}"></i> {selectedDay.planning ? 'Tag sichtbar machen' : 'Planungsmodus einschalten'}
					</button>
					<button class="btn btn-ghost btn-sm text-error" onclick={() => removeDay(selectedDay!.id)}>
						<i class="fa-solid fa-trash"></i> Tag löschen
					</button>
				{/if}
				<div class="flex flex-wrap gap-2 ml-auto">
					<input class="input input-bordered input-sm" placeholder="Neuer Tag, z.B. Tag 1 – Mittwoch" bind:value={newDayLabel} />
					<input type="date" class="input input-bordered input-sm w-40" bind:value={newDayDate} aria-label="Datum (optional)" />
					<button class="btn btn-outline btn-sm" onclick={addDay} disabled={!newDayLabel.trim()}>
						<i class="fa-solid fa-plus"></i> Tag anlegen
					</button>
				</div>
			</div>
			{/if}

			{#if selectedDay?.planning}
				<p role="status" class="bg-base-200 px-4 py-2 text-sm">
					<i class="fa-solid fa-eye-slash" aria-hidden="true"></i> <strong>Planungsmodus</strong> – nur das Orga-Team sieht diesen Tag. In „Mein Plan“ fehlt er, und es gehen keine Slack-Nachrichten an die eingeteilten Personen.
				</p>
			{/if}
			{#if !selectedDayId}
				<p class="text-sm text-base-content/60">{canEdit ? 'Zuerst einen Tag anlegen.' : 'Noch keine Tage angelegt.'}</p>
			{:else}
			{#if warnings.length}
				<details class="bg-warning/15 px-4 py-2 text-sm">
					<summary class="cursor-pointer font-semibold">
						<i class="fa-solid fa-triangle-exclamation text-warning"></i> {warnings.length} Warnung{warnings.length === 1 ? '' : 'en'} an diesem Tag
					</summary>
					<ul class="mt-2 list-disc pl-5">
						{#each warnings as w (w.key)}<li>{w.text}</li>{/each}
					</ul>
					<p class="text-base-content/60 mt-1 text-xs">Stummschalten im Lagebild.</p>
				</details>
			{/if}
			{#if loadingItems}
				<span class="loading loading-spinner loading-sm"></span>
			{:else}
				<ScheduleCalendar
					{items}
					{locations}
					date={selectedDay?.date ?? null}
					{people}
					editable={canEdit}
					emptyMessage="Noch keine Programmpunkte für diesen Tag."
					onEdit={openEditItem}
					onDelete={removeItem}
				/>
			{/if}
			{#if canEdit}
				<button class="btn btn-primary btn-sm w-fit" onclick={openNewItem}>
					<i class="fa-solid fa-plus"></i> Programmpunkt hinzufügen
				</button>
			{/if}
		{/if}
		{/if}
	</div>
</div>

{#if showDayModal}
	<div class="modal modal-open">
		<div class="modal-box">
			<h3 class="font-bold text-lg mb-4">Tag bearbeiten</h3>
			<div class="grid grid-cols-1 sm:grid-cols-[1fr_auto] gap-3">
				<fieldset class="fieldset">
					<legend class="fieldset-legend">Bezeichnung</legend>
					<input class="input input-bordered w-full" bind:value={editDayLabel} />
				</fieldset>
				<fieldset class="fieldset">
					<legend class="fieldset-legend">Datum (optional)</legend>
					<input type="date" class="input input-bordered" bind:value={editDayDate} />
				</fieldset>
			</div>
			<p class="text-xs text-base-content/60 mt-2">
				Mit Datum wird der Tag am Konferenztag als „Heute“ markiert und der Kalender zeigt die aktuelle Uhrzeit.
			</p>
			<div class="modal-action">
				<button class="btn" onclick={() => (showDayModal = false)}>Abbrechen</button>
				<button class="btn btn-primary" onclick={saveDay} disabled={!editDayLabel.trim()}>Speichern</button>
			</div>
		</div>
		<button class="modal-backdrop" onclick={() => (showDayModal = false)} aria-label="Schließen"></button>
	</div>
{/if}

{#if showItemModal && itemDayId}
	<ItemModal
		item={editingItem}
		dayId={itemDayId}
		{days}
		dayItems={items}
		{plan}
		{people}
		{groups}
		{locations}
		onClose={() => (showItemModal = false)}
		onSaved={loadItems}
	/>
{/if}
