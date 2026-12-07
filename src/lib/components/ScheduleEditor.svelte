<script lang="ts">
	import { untrack } from 'svelte';
	import type { Group, Location, Person, ScheduleDay, ScheduleItem } from '$lib/types';
	import LocationMap from './LocationMap.svelte';
	import LocationPicker from './LocationPicker.svelte';
	import ScheduleCalendar from './ScheduleCalendar.svelte';
	import DayTabs from './DayTabs.svelte';
	import { parseMinutes, pickInitialDay } from '$lib/utils/dates';
	import { indexLocations, locationCoords, locationPath, sameOrNested } from '$lib/locations';
	import { DEFAULT_SHUTTLE_DETAIL, SHUTTLE_DETAILS, isShuttle, overlaps, type ShuttleDetail } from '$lib/shuttles';
	import { PLANNING_KINDS, plannedFrom, type Warning } from '$lib/positions';
	import { toISODate } from '$lib/utils/dates';
	import { client } from '$lib/api/rumbleClient/client';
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
		if (!eventId) {
			days = [];
			return;
		}
		days = await fetchDays(eventId);
		if (selectedDayId != null && !days.some((d) => d.id === selectedDayId)) selectedDayId = null;
		if (selectedDayId == null && days.length > 0) selectedDayId = pickInitialDay(days)!.id;
	}

	async function loadItems() {
		if (!selectedDayId) {
			items = [];
			return;
		}
		loadingItems = true;
		items = await fetchItems(selectedDayId, locations);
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

	// ---- Programmpunkt-Modal ---------------------------------------------
	let showItemModal = $state(false);
	let editingItem = $state<ScheduleItem | null>(null);
	let itemTime = $state('');
	let itemEndTime = $state('');
	let itemTimeNote = $state('');
	let itemTitle = $state('');
	let itemLocationId = $state<number | null>(null);
	let itemShuttle = $state(false);
	let itemFromLocationId = $state<number | null>(null);
	let itemShuttleDetail = $state<ShuttleDetail>(DEFAULT_SHUTTLE_DETAIL);
	let itemDriverIds = $state<Set<number>>(new Set());
	let itemTeamInfo = $state(false);
	let itemPersonIds = $state<Set<number>>(new Set());
	let personFilter = $state('');
	let groupToAdd = $state<number | null>(null);
	// Wiederkehrende Ereignisse: beim Neuanlegen zusaetzlich auf diesen Tagen anlegen.
	let repeatOnDayIds = $state<Set<number>>(new Set());

	function openNewItem() {
		editingItem = null;
		itemTime = '';
		itemEndTime = '';
		itemTimeNote = '';
		itemTitle = '';
		itemLocationId = null;
		itemShuttle = false;
		itemFromLocationId = null;
		itemShuttleDetail = DEFAULT_SHUTTLE_DETAIL;
		itemDriverIds = new Set();
		itemTeamInfo = false;
		itemPersonIds = new Set();
		personFilter = '';
		groupToAdd = null;
		repeatOnDayIds = new Set();
		showItemModal = true;
	}

	function openEditItem(item: ScheduleItem) {
		editingItem = item;
		itemTime = item.time ?? '';
		itemEndTime = item.endTime ?? '';
		itemTimeNote = item.timeNote ?? '';
		itemTitle = item.title;
		itemLocationId = item.locationId;
		itemShuttle = isShuttle(item);
		itemFromLocationId = item.fromLocationId;
		itemShuttleDetail = item.shuttleDetail;
		itemDriverIds = new Set(item.driverIds);
		itemTeamInfo = item.teamInfo;
		itemPersonIds = new Set(item.personIds);
		personFilter = '';
		groupToAdd = null;
		repeatOnDayIds = new Set();
		showItemModal = true;
	}

	function toggleRepeatDay(id: number) {
		const next = new Set(repeatOnDayIds);
		if (next.has(id)) next.delete(id);
		else next.add(id);
		repeatOnDayIds = next;
	}

	function togglePerson(id: number) {
		const next = new Set(itemPersonIds);
		if (next.has(id)) {
			next.delete(id);
			toggleDriver(id, false);
		} else next.add(id);
		itemPersonIds = next;
	}

	function toggleDriver(id: number, on = !itemDriverIds.has(id)) {
		const next = new Set(itemDriverIds);
		if (on) next.add(id);
		else next.delete(id);
		itemDriverIds = next;
		if (on && !itemPersonIds.has(id)) itemPersonIds = new Set([...itemPersonIds, id]);
	}

	// Wer sitzt am selben Tag schon in einem anderen Shuttle, das sich mit diesem überschneidet?
	const overlapping = $derived.by(() => {
		const out = new Map<number, ScheduleItem>();
		if (!itemShuttle) return out;
		const self = { time: itemTime || null, endTime: itemEndTime || null };
		for (const other of items) {
			if (other.id === editingItem?.id || !isShuttle(other) || !overlaps(self, other)) continue;
			for (const p of other.personIds) if (!out.has(p)) out.set(p, other);
		}
		return out;
	});
	// Wer ist laut Shuttles zu Beginn dieses Punkts nicht am Ort (beim Shuttle: nicht am Start)?
	const locationIndex = $derived(indexLocations(locations));
	const elsewhere = $derived.by(() => {
		const out = new Map<number, number>();
		const target = itemShuttle ? itemFromLocationId : itemLocationId;
		const minutes = parseMinutes(itemTime || null);
		if (!plan || target == null || minutes == null) return out;
		const others = plan.shuttles.filter((s) => s.id !== editingItem?.id);
		for (const p of itemPersonIds) {
			const pos = plannedFrom(plan.starts.get(p) ?? null, others, p, minutes, itemShuttle);
			if (pos != null && !sameOrNested(pos, target, locationIndex)) out.set(p, pos);
		}
		return out;
	});
	const driverCount = $derived([...itemDriverIds].filter((id) => itemPersonIds.has(id)).length);

	function addGroupMembers() {
		if (groupToAdd == null) return;
		const group = groups.find((g) => g.id === groupToAdd);
		if (!group) return;
		const next = new Set(itemPersonIds);
		for (const id of group.personIds) next.add(id);
		itemPersonIds = next;
	}

	// Ohne eigene Koordinate die des Eltern-Orts (Plenarsaal -> Landtag).
	let selectedCoords = $derived(itemLocationId != null ? locationCoords(itemLocationId, locationIndex) : null);

	async function saveItem() {
		if (!selectedDayId) return;
		const input = {
			time: itemTime || null,
			endTime: itemEndTime || null,
			timeNote: itemTimeNote.trim() || null,
			title: itemTitle.trim(),
			locationId: itemLocationId,
			fromLocationId: itemShuttle ? itemFromLocationId : null,
			shuttleDetail: itemShuttleDetail,
			teamInfo: itemTeamInfo
		};

		let itemId = editingItem?.id;
		let repeatedIds: number[] = [];
		if (editingItem) {
			await client.mutate.updateItem({ __args: { id: editingItem.id, dayId: selectedDayId, ...input } });
		} else {
			const dayIds = [selectedDayId, ...[...repeatOnDayIds].filter((d) => d !== selectedDayId)];
			// (die Client-Typen kennen Listen von Skalaren als Rückgabe nicht, daher der Cast)
			[itemId, ...repeatedIds] = (await client.mutate.createItem({ __args: { dayIds, ...input } } as never)) as unknown as number[];
		}

		const before = new Set(editingItem?.personIds ?? []);
		const driversBefore = new Set(editingItem?.driverIds ?? []);
		const isDriver = (id: number) => itemShuttle && itemDriverIds.has(id);
		const toAdd = [...itemPersonIds].filter((id) => !before.has(id));
		const toRemove = [...before].filter((id) => !itemPersonIds.has(id));
		const driverChanged = [...itemPersonIds].filter((id) => before.has(id) && isDriver(id) !== driversBefore.has(id));
		const affectedIds = [itemId!, ...repeatedIds];
		await Promise.all(
			affectedIds.flatMap((id) => [
				...[...toAdd, ...driverChanged].map((personId) => setAssignment(id, personId, true, isDriver(personId))),
				...toRemove.map((personId) => setAssignment(id, personId, false))
			])
		);

		showItemModal = false;
		await loadItems();
	}

	function setAssignment(itemId: number, personId: number, assigned: boolean, driver?: boolean) {
		return client.mutate.setAssignment({ __args: { itemId, personId, assigned, driver } });
	}

	async function removeItem(id: number) {
		if (!confirm('Programmpunkt wirklich löschen?')) return;
		await client.mutate.deleteItem({ __args: { id } });
		await loadItems();
	}

	let filteredPeople = $derived(people.filter((p) => p.name.toLowerCase().includes(personFilter.toLowerCase())));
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

			{#if !selectedDayId}
				<p class="text-sm text-base-content/60">{canEdit ? 'Zuerst einen Tag anlegen.' : 'Noch keine Tage angelegt.'}</p>
			{:else}
			{#if warnings.length}
				<details class="bg-warning/15 px-4 py-2 text-sm">
					<summary class="cursor-pointer font-semibold">
						<i class="fa-solid fa-triangle-exclamation text-warning"></i> {warnings.length} Shuttle-Warnung{warnings.length === 1 ? '' : 'en'} an diesem Tag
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

{#if showItemModal}
	<div class="modal modal-open">
		<div class="modal-box max-w-2xl">
			<h3 class="font-bold text-lg mb-4">{editingItem ? 'Programmpunkt bearbeiten' : 'Neuer Programmpunkt'}</h3>

			<div class="grid grid-cols-2 sm:grid-cols-4 gap-3">
				<fieldset class="fieldset">
					<legend class="fieldset-legend">Von</legend>
					<input class="input input-bordered w-full" type="time" bind:value={itemTime} />
				</fieldset>
				<fieldset class="fieldset">
					<legend class="fieldset-legend">Bis (optional)</legend>
					<input class="input input-bordered w-full" type="time" bind:value={itemEndTime} />
				</fieldset>
				<fieldset class="fieldset col-span-2 sm:col-span-4">
					<legend class="fieldset-legend">Zeit-Hinweis (optional, z.B. „danach“, „open end“)</legend>
					<input class="input input-bordered w-full" bind:value={itemTimeNote} />
				</fieldset>
				<fieldset class="fieldset col-span-2">
					<legend class="fieldset-legend">Programmpunkt</legend>
					<input class="input input-bordered w-full" bind:value={itemTitle} />
				</fieldset>
				<label class="label cursor-pointer gap-2 col-span-2 sm:col-span-4">
					<input type="checkbox" class="toggle toggle-sm" bind:checked={itemShuttle} />
					<span class="label-text"><i class="fa-solid fa-van-shuttle"></i> Shuttle – bringt die eingeteilten Personen von einem Ort zum anderen</span>
				</label>
				{#if itemShuttle}
					<fieldset class="fieldset sm:col-span-2">
						<legend class="fieldset-legend">Von</legend>
						<LocationPicker {locations} bind:value={itemFromLocationId} placeholder="Startort wählen…" label="Von" />
					</fieldset>
				{/if}
				{#if itemShuttle}
					<fieldset class="fieldset col-span-2 sm:col-span-4 order-last">
						<legend class="fieldset-legend">In der Slack-Nachricht</legend>
						<select class="select select-bordered w-full" bind:value={itemShuttleDetail}>
							{#each SHUTTLE_DETAILS as d (d.id)}<option value={d.id}>{d.label}</option>{/each}
						</select>
					</fieldset>
				{/if}
				<fieldset class="fieldset sm:col-span-2">
					<legend class="fieldset-legend">{itemShuttle ? 'Nach' : 'Ort'}</legend>
					<LocationPicker {locations} bind:value={itemLocationId} noneLabel="Keine Location" label={itemShuttle ? 'Nach' : 'Ort'} />
				</fieldset>
				<label class="label cursor-pointer gap-2 self-end pb-3 sm:col-span-2">
					<input type="checkbox" class="checkbox checkbox-sm" bind:checked={itemTeamInfo} />
					<span class="label-text">Team-Info anzeigen</span>
				</label>
			</div>

			{#if !editingItem && days.length > 1}
				<div class="mt-3">
					<span class="text-sm font-semibold">Wiederkehrend – zusätzlich anlegen an:</span>
					<div class="flex flex-wrap gap-2 mt-1">
						{#each days.filter((d) => d.id !== selectedDayId) as day (day.id)}
							<label class="label cursor-pointer gap-2 border border-base-300 px-2 py-1">
								<input
									type="checkbox"
									class="checkbox checkbox-sm"
									checked={repeatOnDayIds.has(day.id)}
									onchange={() => toggleRepeatDay(day.id)}
								/>
								<span class="label-text">{day.label}</span>
							</label>
						{/each}
					</div>
				</div>
			{/if}

			{#if selectedCoords}
				<div class="mt-3">
					<LocationMap lat={selectedCoords.lat} lng={selectedCoords.lng} height="160px" />
				</div>
			{/if}

			{#if groups.length > 0}
				<div class="flex items-center gap-2 mt-4">
					<select class="select select-bordered select-sm flex-1" bind:value={groupToAdd}>
						<option value={null}>Gruppe übernehmen…</option>
						{#each groups as group (group.id)}
							{@const added = group.personIds.filter((id) => !itemPersonIds.has(id)).length}
							<option value={group.id}>{group.name} ({group.personIds.length}{added && added < group.personIds.length ? `, +${added} neu` : ''})</option>
						{/each}
					</select>
					<button class="btn btn-outline btn-sm" onclick={addGroupMembers} disabled={groupToAdd == null}>
						<i class="fa-solid fa-users"></i> Hinzufügen
					</button>
				</div>
			{/if}

			<div class="mt-4">
				<div class="flex items-center justify-between mb-1 gap-2">
					<span class="text-sm font-semibold">
						Personen
						<span class="font-normal text-base-content/60" aria-live="polite">
							· {itemPersonIds.size}{#if itemShuttle} ({driverCount} Fahrer, {itemPersonIds.size - driverCount} Mitfahrende){/if}
						</span>
					</span>
					<input class="input input-bordered input-xs" placeholder="Filtern…" bind:value={personFilter} />
				</div>
				<div class="grid grid-cols-2 sm:grid-cols-3 gap-1 max-h-56 overflow-auto border border-base-300 p-2">
					{#each filteredPeople as p (p.id)}
						{@const clash = overlapping.get(p.id)}
						{@const away = elsewhere.get(p.id)}
						<div class="flex items-center gap-1">
							<label class="label cursor-pointer justify-start gap-2 text-sm min-w-0 flex-1">
								<input
									type="checkbox"
									class="checkbox checkbox-sm"
									checked={itemPersonIds.has(p.id)}
									onchange={() => togglePerson(p.id)}
								/>
								<span class="truncate">{p.name}</span>
								{#if clash}
									<i
										class="fa-solid fa-triangle-exclamation text-warning"
										title="Sitzt {clash.time ?? ''}{clash.endTime ? `–${clash.endTime}` : ''} schon im Shuttle {clash.locationLabel ?? clash.title}"
										aria-label="Sitzt zur gleichen Zeit in einem anderen Shuttle"
									></i>
								{/if}
								{#if away != null}
									<i
										class="fa-solid fa-location-dot text-warning"
										title="Ist laut Lagebild dann in {locationPath(away, locationIndex)}"
										aria-label="Ist laut Lagebild dann in {locationPath(away, locationIndex)}"
									></i>
								{/if}
							</label>
							{#if itemShuttle}
								<button
									type="button"
									class="btn btn-xs btn-square {itemDriverIds.has(p.id) ? 'btn-primary' : 'btn-ghost opacity-40'}"
									title="Fährt dieses Shuttle"
									aria-label="{p.name} fährt"
									aria-pressed={itemDriverIds.has(p.id)}
									onclick={() => toggleDriver(p.id)}
								>
									<i class="fa-solid fa-steering-wheel"></i>
								</button>
							{/if}
						</div>
					{/each}
				</div>
			</div>

			<div class="modal-action">
				<button class="btn" onclick={() => (showItemModal = false)}>Abbrechen</button>
				<button
					class="btn btn-primary"
					onclick={saveItem}
					disabled={!itemTitle.trim() || (itemShuttle && (itemFromLocationId == null || itemLocationId == null))}
				>
					Speichern
				</button>
			</div>
		</div>
		<button class="modal-backdrop" onclick={() => (showItemModal = false)} aria-label="Schließen"></button>
	</div>
{/if}
