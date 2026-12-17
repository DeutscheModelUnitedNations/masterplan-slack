<!--
	Dialog „Programmpunkt bearbeiten / neu“ - genutzt im Ablaufplan-Editor und (Stift) im Lagebild.
	Liest seine Startwerte einmal beim Öffnen; nach dem Speichern onSaved, dann schließen.
-->
<script lang="ts">
	import { untrack } from 'svelte';
	import type { Group, Location, Person, ScheduleDay, ScheduleItem } from '$lib/types';
	import LocationMap from './LocationMap.svelte';
	import LocationPicker from './LocationPicker.svelte';
	import { parseMinutes } from '$lib/utils/dates';
	import { indexLocations, locationCoords, locationPath, sameOrNested } from '$lib/locations';
	import { DEFAULT_SHUTTLE_DETAIL, SHUTTLE_DETAILS, isShuttle, overlaps, type ShuttleDetail } from '$lib/shuttles';
	import { doubleBooked, plannedFrom } from '$lib/positions';
	import { client } from '$lib/api/rumbleClient/client';
	import { act } from '$lib/api/call';
	import { fetchRoute, type Route } from '$lib/api/places';
	import { describeChanges, mergeStates, stateOf, type ItemConflict, type ItemState, type Names } from '$lib/itemState';

	let {
		item,
		dayId,
		days,
		dayItems,
		plan,
		people,
		groups,
		locations,
		onClose,
		onSaved
	}: {
		// null = neuer Programmpunkt
		item: ScheduleItem | null;
		dayId: number;
		days: ScheduleDay[];
		// Punkte desselben Tags (für „sitzt schon in einem anderen Shuttle“)
		dayItems: ScheduleItem[];
		// Tagesbeginn je Person und Shuttles des Tages aus dem Lagebild (für „ist laut Lagebild woanders“)
		plan: { starts: Map<number, number | null>; shuttles: ScheduleItem[] } | null;
		people: Person[];
		groups: Group[];
		locations: Location[];
		onClose: () => void;
		onSaved: () => void;
	} = $props();

	const start = untrack(() => item);
	let itemTime = $state(start?.time ?? '');
	let itemEndTime = $state(start?.endTime ?? '');
	let itemTimeNote = $state(start?.timeNote ?? '');
	let itemTitle = $state(start?.title ?? '');
	let itemLocationId = $state<number | null>(start?.locationId ?? null);
	let itemShuttle = $state(start ? isShuttle(start) : false);
	let itemFromLocationId = $state<number | null>(start?.fromLocationId ?? null);
	let itemShuttleDetail = $state<ShuttleDetail>(start?.shuttleDetail ?? DEFAULT_SHUTTLE_DETAIL);
	let itemDriverIds = $state<Set<number>>(new Set(start?.driverIds ?? []));
	let itemTeamInfo = $state(start?.teamInfo ?? false);
	let itemInfo = $state(start?.info ?? false);
	let itemPersonIds = $state<Set<number>>(new Set(start?.personIds ?? []));
	let personFilter = $state('');
	let groupToAdd = $state<number | null>(null);
	// Wiederkehrende Ereignisse: beim Neuanlegen zusaetzlich auf diesen Tagen anlegen.
	let repeatOnDayIds = $state<Set<number>>(new Set());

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

	// Wer ist am selben Tag zur gleichen Zeit schon bei einem anderen Termin oder in einem anderen Shuttle?
	const overlapping = $derived.by(() => {
		const out = new Map<number, ScheduleItem>();
		const self = { time: itemTime || null, endTime: itemEndTime || null, info: !itemShuttle && itemInfo, fromLocationId: itemShuttle ? (itemFromLocationId ?? -1) : null };
		for (const other of dayItems) {
			if (other.id === item?.id || !(itemShuttle && isShuttle(other) ? overlaps(self, other) : doubleBooked(self, other))) continue;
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
		const others = plan.shuttles.filter((s) => s.id !== item?.id);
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
	const fromCoords = $derived(itemShuttle && itemFromLocationId != null ? locationCoords(itemFromLocationId, locationIndex) : null);

	// Shuttle: Autoroute zwischen Start und Ziel (über den Server, OSRM) für Karte und Fahrtzeit.
	let route = $state<Route | null>(null);
	let routeState = $state<'idle' | 'loading' | 'none'>('idle');
	$effect(() => {
		const a = fromCoords;
		const b = selectedCoords;
		route = null;
		routeState = 'idle';
		if (!a || !b) return;
		let stale = false;
		routeState = 'loading';
		const timer = setTimeout(async () => {
			const r = await fetchRoute(a, b);
			if (stale) return;
			route = r;
			routeState = r ? 'idle' : 'none';
		}, 300);
		return () => {
			stale = true;
			clearTimeout(timer);
		};
	});
	const driveMinutes = $derived(route ? Math.max(1, Math.round(route.duration / 60)) : null);
	// „Bis“ = Abfahrt + Fahrtzeit, auf 5 Minuten aufgerundet.
	function takeEndTime() {
		const startMin = parseMinutes(itemTime || null);
		if (startMin == null || driveMinutes == null) return;
		const end = Math.min(24 * 60 - 1, Math.ceil((startMin + driveMinutes) / 5) * 5);
		itemEndTime = `${String(Math.floor(end / 60)).padStart(2, '0')}:${String(end % 60).padStart(2, '0')}`;
	}

	// ---- Speichern mit Überschreibschutz ($lib/itemState) ----------------------
	// Der Stand, auf dem diese Bearbeitung aufsetzt.
	let base = $state.raw<ItemState | null>(start && stateOf(start));
	let conflict = $state.raw<ItemConflict | null>(null);
	let saving = $state(false);

	const names: Names = {
		person: (id) => people.find((p) => p.id === id)?.name ?? '?',
		location: (id) => locationPath(id, locationIndex) ?? '?',
		day: (id) => days.find((d) => d.id === id)?.label ?? '?'
	};

	const mine = (): ItemState => ({
		dayId: base?.dayId ?? dayId,
		time: itemTime || null,
		endTime: itemEndTime || null,
		timeNote: itemTimeNote.trim() || null,
		title: itemTitle.trim(),
		locationId: itemLocationId,
		fromLocationId: itemShuttle ? itemFromLocationId : null,
		shuttleDetail: itemShuttleDetail,
		teamInfo: itemTeamInfo,
		info: !itemShuttle && itemInfo,
		people: [...itemPersonIds].map((id) => ({ id, driver: itemShuttle && itemDriverIds.has(id) }))
	});

	function fill(s: ItemState) {
		itemTime = s.time ?? '';
		itemEndTime = s.endTime ?? '';
		itemTimeNote = s.timeNote ?? '';
		itemTitle = s.title;
		itemLocationId = s.locationId;
		itemShuttle = s.fromLocationId != null;
		itemFromLocationId = s.fromLocationId;
		itemShuttleDetail = s.shuttleDetail;
		itemTeamInfo = s.teamInfo;
		itemInfo = s.info;
		itemPersonIds = new Set(s.people.map((p) => p.id));
		itemDriverIds = new Set(s.people.filter((p) => p.driver).map((p) => p.id));
	}

	async function saveItem() {
		if (saving) return;
		saving = true;
		const state = mine();
		const { dayId: onDay, ...input } = state;
		let result: ItemConflict | null = null;
		const ok = await act(async () => {
			if (item) result = (await client.mutate.updateItem({ __args: { id: item.id, dayId: onDay, base, ...input } } as never)) as unknown as ItemConflict | null;
			else await client.mutate.createItem({ __args: { dayIds: [onDay, ...[...repeatOnDayIds].filter((d) => d !== onDay)], ...input } } as never);
		});
		saving = false;
		if (!ok) return;
		conflict = result;
		if (conflict) return;
		onSaved();
		onClose();
	}

	const merge = $derived(conflict && base ? mergeStates(base, mine(), conflict.current, names) : null);
	function keepMine() {
		if (!merge || !conflict) return;
		const { merged } = merge;
		base = conflict.current;
		fill(merged);
		saveItem();
	}
	function takeTheirs() {
		if (!conflict) return;
		base = conflict.current;
		fill(conflict.current);
		conflict = null;
		onSaved();
	}

	let filteredPeople = $derived(people.filter((p) => p.name.toLowerCase().includes(personFilter.toLowerCase())));
</script>

<div class="modal modal-open">
	<div class="modal-box max-w-2xl">
		<h3 class="font-bold text-lg mb-4">{item ? 'Programmpunkt bearbeiten' : 'Neuer Programmpunkt'}</h3>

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
			{#if !itemShuttle}
				<label class="label cursor-pointer gap-2 col-span-2 sm:col-span-4">
					<input type="checkbox" class="toggle toggle-sm" bind:checked={itemInfo} />
					<span class="label-text"><i class="fa-solid fa-circle-info"></i> Nur ein Hinweis, kein Termin – löst keine Warnungen aus</span>
				</label>
			{/if}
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

		{#if !item && days.length > 1}
			<div class="mt-3">
				<span class="text-sm font-semibold">Wiederkehrend – zusätzlich anlegen an:</span>
				<div class="flex flex-wrap gap-2 mt-1">
					{#each days.filter((d) => d.id !== dayId) as day (day.id)}
						<label class="label cursor-pointer gap-2 border border-base-300 px-2 py-1">
							<input type="checkbox" class="checkbox checkbox-sm" checked={repeatOnDayIds.has(day.id)} onchange={() => toggleRepeatDay(day.id)} />
							<span class="label-text">{day.label}</span>
						</label>
					{/each}
				</div>
			</div>
		{/if}

		{#if selectedCoords}
			<div class="mt-3">
				<LocationMap
					lat={selectedCoords.lat}
					lng={selectedCoords.lng}
					height={fromCoords ? '220px' : '160px'}
					from={fromCoords}
					line={route?.coordinates ?? null}
				/>
			</div>
		{/if}
		{#if itemShuttle && fromCoords && selectedCoords}
			<div class="mt-2 flex flex-wrap items-center gap-x-3 gap-y-1 text-sm" aria-live="polite">
				{#if routeState === 'loading'}
					<span class="loading loading-spinner loading-xs"></span><span class="opacity-70">Route wird berechnet…</span>
				{:else if route && driveMinutes != null}
					<span><i class="fa-solid fa-car-side text-primary mr-1" aria-hidden="true"></i>Fahrtzeit ca. <strong>{driveMinutes} Min.</strong></span>
					<span class="opacity-60">{(route.distance / 1000).toLocaleString('de-DE', { maximumFractionDigits: 1 })} km mit dem Auto</span>
					{#if itemTime}
						<button type="button" class="btn btn-ghost btn-xs" onclick={takeEndTime} title="Bis = Abfahrt + Fahrtzeit, auf 5 Minuten aufgerundet">
							<i class="fa-solid fa-clock"></i> Als „Bis“ übernehmen
						</button>
					{/if}
				{:else if routeState === 'none'}
					<span class="opacity-60">Keine Route gefunden.</span>
				{/if}
			</div>
		{:else if itemShuttle && itemFromLocationId != null && itemLocationId != null}
			<p class="mt-2 text-xs opacity-60">Für Route und Fahrtzeit brauchen Start und Ziel Koordinaten (unter Orte).</p>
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
							<input type="checkbox" class="checkbox checkbox-sm" checked={itemPersonIds.has(p.id)} onchange={() => togglePerson(p.id)} />
							<span class="truncate">{p.name}</span>
							{#if item?.addedIds.includes(p.id)}<i class="fa-solid fa-plus text-info" title="nachträglich hinzugefügt" aria-label="nachträglich hinzugefügt"></i>{/if}
							{#if clash}
								<i
									class="fa-solid fa-triangle-exclamation text-warning"
									title="{clash.time ?? ''}{clash.endTime ? `–${clash.endTime}` : ''} schon {isShuttle(clash) ? `im Shuttle ${clash.locationLabel ?? clash.title}` : `bei „${clash.title}“`}"
									aria-label="Zur gleichen Zeit schon eingeteilt: {clash.title}"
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

		{#if conflict && base && merge}
			<div role="alert" class="bg-warning/15 mt-4 flex flex-col gap-2 px-4 py-3 text-sm">
				<p class="font-semibold">
					<i class="fa-solid fa-triangle-exclamation text-warning" aria-hidden="true"></i>
					Noch nicht gespeichert: {conflict.by ?? 'Jemand anderes'} hat diesen Punkt inzwischen geändert{conflict.at
						? ` (${new Date(conflict.at).toLocaleTimeString('de-DE', { hour: '2-digit', minute: '2-digit' })} Uhr)`
						: ''}.
				</p>
				<ul class="list-disc pl-5">
					{#each describeChanges(base, conflict.current, names) as line (line)}<li>{line}</li>{/each}
				</ul>
				{#if merge.clashes.length}
					<p><strong>Auch von dir geändert: {merge.clashes.join(', ')}.</strong> Wenn du speicherst, gilt dort deine Version.</p>
				{:else}
					<p>Das betrifft andere Angaben als deine. Wenn du speicherst, bleibt beides erhalten.</p>
				{/if}
				<div class="flex flex-wrap gap-2">
					<button class="btn btn-primary btn-sm" onclick={keepMine} disabled={saving}>Meine Änderungen trotzdem speichern</button>
					<button class="btn btn-sm" onclick={takeTheirs} disabled={saving}>Deren Stand laden</button>
				</div>
			</div>
		{/if}

		<div class="modal-action">
			<button class="btn" onclick={onClose}>Abbrechen</button>
			<button
				class="btn btn-primary"
				onclick={saveItem}
				disabled={saving || conflict != null || !itemTitle.trim() || (itemShuttle && (itemFromLocationId == null || itemLocationId == null))}
			>
				Speichern
			</button>
		</div>
	</div>
	<button class="modal-backdrop" onclick={onClose} aria-label="Schließen"></button>
</div>
