<!--
	Lagebild: wer gerade wo ist (aus Startorten und Shuttles, siehe $lib/positions), Warnungen, die
	Shuttles des Tages zum Abhaken und die Startorte. Aktualisiert sich alle 20 Sekunden.
-->
<script lang="ts">
	import { tick } from 'svelte';
	import { fetchDays, fetchItems } from '$lib/api/schedule';
	import { client } from '$lib/api/rumbleClient/client';
	import { act } from '$lib/api/call';
	import { ancestry, indexLocations, locationTree } from '$lib/locations';
	import type { Position, Warning, WarningPart } from '$lib/positions';
	import { pickInitialDay, toISODate } from '$lib/utils/dates';
	import type { Group, Location, Person, ScheduleDay, ScheduleItem } from '$lib/types';
	import DayTabs from './DayTabs.svelte';
	import DayStarts from './DayStarts.svelte';
	import ShuttleCard from './ShuttleCard.svelte';
	import DayMovements from './DayMovements.svelte';
	import ItemModal from './ItemModal.svelte';

	let {
		people,
		locations,
		groups,
		eventId,
		canEdit,
		canEditSchedule = false
	}: {
		people: Person[];
		locations: Location[];
		groups: Group[];
		eventId: number | null;
		canEdit: boolean;
		// schedule.edit: Stift an jeder Fahrt öffnet den Programmpunkt-Dialog hier im Lagebild
		canEditSchedule?: boolean;
	} = $props();

	interface Lage {
		lateMinutes: number;
		positions: ({ personId: number } & Position)[];
		starts: { personId: number; locationId: number | null }[];
		warnings: (Warning & { muted: boolean })[];
		shuttles: ScheduleItem[];
	}

	let days = $state<ScheduleDay[]>([]);
	let dayId = $state<number | null>(null);
	const day = $derived(days.find((d) => d.id === dayId) ?? null);
	let lage = $state<Lage | null>(null);
	let loadedAt = $state<Date | null>(null);
	let groupId = $state<number | null>(null);
	let mode = $state<'now' | 'day'>('now');
	let editing = $state<ScheduleItem | null>(null);
	let editingDayItems = $state<ScheduleItem[]>([]);
	// Tagesverlauf von außen steuern (Links in den Warnungen)
	let dayTab = $state<'plan' | 'load' | 'routes'>('plan');
	let daySearch = $state('');
	let openTrip = $state<number | null>(null);

	// Programmpunkt in einer Warnung: mit schedule.edit der Dialog; bei Verspätung (oder ohne Recht)
	// die Fahrt im Tagesverlauf aufgeklappt, dort wird abgehakt.
	const LATE = ['late_departure', 'late_arrival'];
	const shuttle = (itemId: number) => lage?.shuttles.find((s) => s.id === itemId) ?? null;
	const editsItem = (w: Warning) => canEditSchedule && !LATE.includes(w.kind);
	const linkable = (w: Warning, part: WarningPart) =>
		typeof part !== 'string' && ('personId' in part || editsItem(w) || shuttle(part.itemId) != null);
	async function follow(w: Warning, part: WarningPart) {
		if (typeof part === 'string' || !day) return;
		if ('personId' in part) {
			mode = 'day';
			dayTab = 'routes';
			daySearch = part.text;
			return;
		}
		if (editsItem(w)) {
			const all = await fetchItems(day.id, locations);
			const item = all.find((i) => i.id === part.itemId);
			if (item) {
				editingDayItems = all;
				editing = item;
				return;
			}
		}
		if (!shuttle(part.itemId)) return;
		mode = 'day';
		dayTab = 'plan';
		openTrip = part.itemId;
		await tick();
		document.getElementById(`trip-${part.itemId}`)?.scrollIntoView({ block: 'center', behavior: 'smooth' });
	}

	$effect(() => {
		if (!eventId) return;
		fetchDays(eventId).then((d) => {
			days = d;
			dayId = pickInitialDay(d)?.id ?? null;
		});
	});

	async function load() {
		const id = dayId;
		if (!id) return;
		const now = new Date();
		const data = (await client.query.lagebild({
			__args: { dayId: id, today: toISODate(now), minutes: now.getHours() * 60 + now.getMinutes() }
		} as never)) as unknown as Lage;
		if (id !== dayId) return;
		const at = (v: Date | string | null) => (v ? new Date(v) : null);
		lage = { ...data, shuttles: data.shuttles.map((i) => ({ ...i, departedAt: at(i.departedAt), arrivedAt: at(i.arrivedAt) })) };
		loadedAt = now;
	}
	$effect(() => {
		dayId;
		lage = null;
		load();
		const timer = setInterval(load, 20_000);
		return () => clearInterval(timer);
	});

	const index = $derived(indexLocations(locations));
	const nameOf = $derived(new Map(people.map((p) => [p.id, p.name])));
	const inFilter = $derived.by(() => {
		const g = groups.find((x) => x.id === groupId);
		return (personId: number | null) => !g || personId == null || g.personIds.includes(personId);
	});
	const positions = $derived((lage?.positions ?? []).filter((p) => inFilter(p.personId)));

	// Personen je Ort, und Zählung inklusive aller Unterorte.
	const here = $derived.by(() => {
		const map = new Map<number, number[]>();
		for (const p of positions) if (p.kind === 'at') map.set(p.locationId, [...(map.get(p.locationId) ?? []), p.personId]);
		return map;
	});
	const total = $derived.by(() => {
		const map = new Map<number, number>();
		for (const [loc, ids] of here) for (const a of ancestry(loc, index)) map.set(a.id, (map.get(a.id) ?? 0) + ids.length);
		return map;
	});
	const transit = $derived.by(() => {
		const map = new Map<number, number[]>();
		for (const p of positions) if (p.kind === 'transit') map.set(p.itemId, [...(map.get(p.itemId) ?? []), p.personId]);
		return map;
	});
	const unknown = $derived(positions.filter((p) => p.kind === 'unknown').map((p) => p.personId));
	const warnings = $derived((lage?.warnings ?? []).filter((w) => inFilter(w.personId)));
	const active = $derived(warnings.filter((w) => !w.muted));
	const muted = $derived(warnings.filter((w) => w.muted));
	const names = (ids: number[]) =>
		ids
			.map((id) => nameOf.get(id) ?? `#${id}`)
			.sort((a, b) => a.localeCompare(b, 'de'))
			.join(', ');

	async function mute(key: string, on: boolean) {
		if (eventId && (await act(() => client.mutate.muteWarning({ __args: { eventId: eventId!, key, muted: on } })))) load();
	}
	async function setLate(value: string) {
		const minutes = Number(value);
		if (eventId && (await act(() => client.mutate.setShuttleLateMinutes({ __args: { eventId: eventId!, minutes } })))) load();
	}
	const clock = (d: Date) => d.toLocaleTimeString('de-DE', { hour: '2-digit', minute: '2-digit' });
</script>

{#if !eventId}
	<p class="text-base-content/60 text-sm">Erst eine Veranstaltung auswählen.</p>
{:else}
	<DayTabs {days} bind:selectedId={dayId} />
	{#if day}
		<div class="flex flex-wrap items-center gap-3 text-sm">
			<div class="join" role="group" aria-label="Ansicht">
				<button class="btn btn-sm join-item {mode === 'now' ? 'btn-primary' : ''}" aria-pressed={mode === 'now'} onclick={() => (mode = 'now')}>Jetzt</button>
				<button class="btn btn-sm join-item {mode === 'day' ? 'btn-primary' : ''}" aria-pressed={mode === 'day'} onclick={() => (mode = 'day')}>Tagesverlauf</button>
			</div>
			<select class="select select-bordered select-sm" bind:value={groupId} aria-label="Nach Gruppe filtern">
				<option value={null}>Alle Personen</option>
				{#each groups as g (g.id)}<option value={g.id}>{g.name}</option>{/each}
			</select>
			{#if loadedAt}<span class="text-base-content/60">Stand {clock(loadedAt)}</span>{/if}
			<button class="btn btn-ghost btn-sm" onclick={load} aria-label="Aktualisieren"><i class="fa-solid fa-rotate"></i></button>
			{#if canEdit && lage}
				<label class="ml-auto flex items-center gap-2">
					Verspätet nach
					<input
						type="number"
						min="0"
						max="240"
						class="input input-bordered input-sm w-20"
						value={lage.lateMinutes}
						onchange={(e) => setLate((e.target as HTMLInputElement).value)}
					/>
					Minuten
				</label>
			{/if}
		</div>

		{#if !lage}
			<span class="loading loading-spinner loading-sm"></span>
		{:else if mode === 'day'}
			<DayMovements
				shuttles={lage.shuttles}
				starts={lage.starts}
				{people}
				{locations}
				filter={inFilter}
				{canEdit}
				onChange={load}
				onEditItem={canEditSchedule ? (item) => (editing = item) : undefined}
				bind:tab={dayTab}
				bind:search={daySearch}
				bind:openTrip
				now={loadedAt && day.date === toISODate(loadedAt) ? loadedAt.getHours() * 60 + loadedAt.getMinutes() : null}
			/>
		{:else}
			<section class="flex flex-col gap-2" aria-label="Warnungen">
				<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">
					Warnungen {#if active.length}<span class="badge badge-warning align-middle">{active.length}</span>{/if}
				</h2>
				{#each active as w (w.key)}
					<div class="bg-warning/15 flex items-start gap-3 px-4 py-2 text-sm">
						<i class="fa-solid fa-triangle-exclamation text-warning mt-0.5" aria-hidden="true"></i>
						<span class="flex-1">
							{#each w.parts ?? [w.text] as part, pi (pi)}
								{#if typeof part === 'string'}{part}{:else if linkable(w, part)}<button
										type="button"
										class="link link-hover font-semibold"
										title={'personId' in part ? 'Tagesverlauf dieser Person' : editsItem(w) ? 'Bearbeiten' : 'Fahrt öffnen'}
										onclick={() => follow(w, part)}>{part.text}</button
									>{:else}{part.text}{/if}
							{/each}
						</span>
						{#if canEdit}
							<button class="btn btn-ghost btn-xs" onclick={() => mute(w.key, true)} title="Diese Warnung stummschalten">
								<i class="fa-solid fa-bell-slash"></i> Stumm
							</button>
						{/if}
					</div>
				{:else}
					<p class="text-base-content/60 text-sm">Keine Warnungen.</p>
				{/each}
				{#if muted.length}
					<details class="text-sm">
						<summary class="text-base-content/60 cursor-pointer">Stumm ({muted.length})</summary>
						{#each muted as w (w.key)}
							<div class="flex items-start gap-3 px-4 py-1 opacity-70">
								<span class="flex-1">{w.text}</span>
								{#if canEdit}<button class="btn btn-ghost btn-xs" onclick={() => mute(w.key, false)}>Wieder anzeigen</button>{/if}
							</div>
						{/each}
					</details>
				{/if}
			</section>

			<section class="flex flex-col gap-2" aria-label="Wer ist wo">
				<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">Wer ist wo</h2>
				{#each locationTree(locations).filter(({ loc }) => total.get(loc.id)) as { loc, depth } (loc.id)}
					<div class="flex flex-col text-sm" style:padding-left="{depth * 1.25}rem">
						<span class="font-semibold">
							<i class="fa-solid fa-location-dot text-primary mr-1" aria-hidden="true"></i>{loc.name}
							<span class="badge badge-sm">{total.get(loc.id)}</span>
						</span>
						{#if here.get(loc.id)}<span class="text-base-content/70 pl-5">{names(here.get(loc.id)!)}</span>{/if}
					</div>
				{/each}
				{#each [...transit] as [itemId, ids] (itemId)}
					{@const sh = lage.shuttles.find((s) => s.id === itemId)}
					<div class="flex flex-col text-sm">
						<span class="font-semibold">
							<i class="fa-solid fa-van-shuttle text-warning mr-1" aria-hidden="true"></i>Unterwegs: {sh?.locationLabel ?? 'Shuttle'}
							<span class="badge badge-sm">{ids.length}</span>
						</span>
						<span class="text-base-content/70 pl-5">{names(ids)}</span>
					</div>
				{/each}
				{#if unknown.length}
					<div class="flex flex-col text-sm">
						<span class="font-semibold">
							<i class="fa-solid fa-circle-question text-base-content/50 mr-1" aria-hidden="true"></i>Nicht erfasst (kein Startort, kein Shuttle)
							<span class="badge badge-sm">{unknown.length}</span>
						</span>
						<span class="text-base-content/50 pl-5">{names(unknown)}</span>
					</div>
				{/if}
			</section>

			<section class="flex flex-col gap-3">
				<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">Shuttles · {day.label}</h2>
				{#each lage.shuttles as item (item.id)}
					<ShuttleCard {item} editor={canEdit} onChange={load} />
				{:else}
					<p class="text-base-content/60 text-sm">Keine Shuttles an diesem Tag. Shuttles werden im Ablaufplan angelegt.</p>
				{/each}
			</section>
		{/if}

		{#key day.id}
			{#if mode === 'now'}<DayStarts
					{day}
					{days}
					{people}
					{groups}
					{locations}
					{canEdit}
					onChange={load}
					planned={new Map((lage?.starts ?? []).map((s) => [s.personId, s.locationId]))}
				/>{/if}
		{/key}
	{:else}
		<p class="text-base-content/60 text-sm">Noch keine Tage angelegt.</p>
	{/if}
{/if}

{#if editing && lage && day}
	<ItemModal
		item={editing}
		dayId={day.id}
		{days}
		dayItems={editingDayItems.length ? editingDayItems : lage.shuttles}
		plan={{ starts: new Map(lage.starts.map((s) => [s.personId, s.locationId])), shuttles: lage.shuttles }}
		{people}
		{groups}
		{locations}
		onClose={() => {
			editing = null;
			editingDayItems = [];
		}}
		onSaved={load}
	/>
{/if}
