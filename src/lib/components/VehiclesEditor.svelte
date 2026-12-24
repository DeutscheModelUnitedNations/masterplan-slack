<!--
	Lagebild → „Fahrzeuge“: je Fahrzeug die Fahrten des Tages auf einer Zeitleiste, rot bei überbucht oder
	doppelt belegt. Mit shuttles.edit lassen sich die Fahrzeuge hier anlegen, ändern und löschen.
-->
<script lang="ts">
	import { ask, change } from '#lib/api/raw.ts';
	import { matchesItem, type Selection } from '#lib/filter.ts';
	import type { LocationIndex } from '#lib/locations.ts';
	import VehicleChart from './VehicleChart.svelte';
	import VehicleIcon from './VehicleIcon.svelte';
	import { client } from '#lib/api/rumbleClient/client.ts';
	import { act } from '#lib/api/call.ts';
	import { fetchVehicles } from '#lib/api/places.ts';
	import FilterLink from './FilterLink.svelte';
	import { momentLabel, outsideRental, overlaps, type VehicleTrip } from '#lib/shuttles.ts';
	import { isoDate } from '#lib/api/schedule.ts';
	import { count } from '#lib/utils/count.ts';
	import { parseMinutes, formatMinutes } from '#lib/utils/dates.ts';
	import {
		VEHICLE_ICONS,
		type ScheduleItem,
		type Vehicle,
		type VehicleIcon as Icon,
		seatsLabel
	} from '#lib/types.ts';
	import { confirmDialog } from '#lib/utils/dialogs.svelte.ts';

	let {
		eventId,
		date = null,
		shuttles,
		selection,
		index,
		now = null,
		canEdit,
		onChange,
		onEditItem,
		transfers = [],
		onTransfer
	}: {
		eventId: number;
		// Tag der Zeitleiste (für den Mietzeitraum)
		date?: string | null;
		shuttles: ScheduleItem[];
		// Filter: Fahrzeuge ohne Treffer fallen weg, passende Fahrten bleiben kräftig
		selection: Selection;
		index: LocationIndex;
		now?: number | null;
		canEdit: boolean;
		onChange: () => void;
		onEditItem?: (item: ScheduleItem) => void;
		// Warnungen „Leerfahrt fehlt“ je Fahrt (at: wo das Fahrzeug steht), Knopf nur mit onTransfer
		transfers?: { itemId: number; text: string; at: string | null }[];
		onTransfer?: (itemId: number) => void;
	} = $props();
	// Je Fahrt die fehlende Leerfahrt davor
	const missing = $derived(new Map(transfers.map((w) => [w.itemId, w])));

	let list = $state<Vehicle[]>([]);
	let editing = $state(false);
	const EMPTY = { name: '', plate: '', availableFrom: '', availableUntil: '' };
	let draft = $state({ ...EMPTY, seats: 8, icon: 'van' as Icon });
	// Was gerade getippt wird, bleibt beim Nachladen stehen.
	let typing: number | null = null;
	async function load() {
		const of = eventId;
		const rows = await fetchVehicles(of);
		if (of === eventId)
			list = rows.map((r) => (r.id === typing && list.find((v) => v.id === r.id)) || r);
	}
	// Alle Fahrten der Veranstaltung: wo ein Fahrzeug morgens steht, sagt der Vortag
	let allTrips = $state.raw<VehicleTrip[]>([]);
	$effect(() => {
		shuttles;
		ask<VehicleTrip[]>('vehicleTrips', { eventId }).then(
			(rows) =>
				(allTrips = rows
					.map((r) => ({ ...r, date: isoDate(r.date)! }))
					.filter((r) => !r.planning || r.date === date)),
			() => {}
		);
	});
	$effect(() => {
		eventId;
		load();
	});

	async function run(work: () => Promise<unknown>) {
		if (await act(work)) onChange();
		await load();
	}
	const save = (v: Vehicle) => {
		typing = null;
		return run(() =>
			client.mutate.updateVehicle({
				__args: {
					id: v.id,
					name: v.name,
					seats: Number(v.seats),
					plate: v.plate || null,
					availableFrom: v.availableFrom || null,
					availableUntil: v.availableUntil || null,
					icon: v.icon
				}
			})
		);
	};
	async function add() {
		if (!draft.name.trim()) return;
		const { name, seats, plate, availableFrom, availableUntil, icon } = draft;
		let id = 0;
		await run(async () => {
			id = await change<number>('createVehicle', {
				eventId,
				name,
				seats: Number(seats),
				plate: plate || null,
				icon,
				availableFrom: availableFrom || null,
				availableUntil: availableUntil || null
			});
		});
		// Nicht angelegt (z. B. Name fehlt): die Eingaben bleiben stehen.
		if (id) draft = { ...EMPTY, seats: draft.seats, icon: draft.icon };
	}
	async function remove(v: Vehicle) {
		if (
			!(await confirmDialog({
				title: `„${v.name}“ löschen?`,
				text: 'Fahrten mit diesem Fahrzeug bleiben, nur ohne Fahrzeug. Das lässt sich nicht rückgängig machen.',
				confirmLabel: 'Löschen',
				danger: true
			}))
		)
			return;
		await run(() => client.mutate.deleteVehicle({ __args: { id: v.id } }));
	}

	// Fahrten mit Uhrzeit; ohne Ende als 30 Minuten gezeichnet
	const timed = $derived(
		shuttles
			.map((s) => {
				const start = parseMinutes(s.time);
				const end = parseMinutes(s.endTime);
				return start == null
					? null
					: { s, start, end: end == null ? start + 30 : end < start ? end + 1440 : end };
			})
			.filter((t) => t != null)
	);
	// Zeitachse: volle Stunden um alle Fahrten, mindestens 6 Stunden
	const from = $derived(
		Math.max(0, Math.floor(Math.min(...timed.map((t) => t.start), 8 * 60) / 60) - 1) * 60
	);
	const to = $derived(
		Math.max(from + 360, Math.ceil(Math.max(...timed.map((t) => t.end), 18 * 60) / 60) * 60)
	);
	const hours = $derived(
		Array.from({ length: (to - from) / 60 + 1 }, (_, i) => from / 60 + i).filter(
			(h, i, a) => a.length < 14 || h % 2 === 0
		)
	);
	const pct = (m: number) => `${((m - from) / (to - from)) * 100}%`;
	// Gesucht wird nach Person, Gruppe oder Ort in den Fahrten; ein Fahrzeug passt auch ohne Fahrt
	const searching = $derived(selection.people != null || selection.places != null);
	const fits = (v: Vehicle) =>
		(!selection.vehicles || selection.vehicles.has(v.id)) &&
		(!searching || shuttles.some((s) => s.vehicleId === v.id && matchesItem(selection, s)));
	const riding = (s: ScheduleItem) => s.personIds.filter((id) => !s.missedIds.includes(id)).length;
	const rows = $derived(
		list.filter(fits).map((v) => {
			const trips = timed.filter((t) => t.s.vehicleId === v.id);
			return {
				v,
				trips: trips.map((t) => ({
					...t,
					dim: searching && !matchesItem(selection, t.s),
					full: riding(t.s) > v.seats,
					out: outsideRental(v, date, t.s.time, t.s.endTime) != null,
					clash: trips.some((o) => o.s.id !== t.s.id && overlaps(o.s, t.s))
				}))
			};
		})
	);
	// Mietzeitraum an diesem Tag: gesperrte Minuten vor bzw. nach (null = nichts gesperrt)
	const blocked = (v: Vehicle) => {
		if (!date) return { before: null, after: null };
		const at = (m: string) =>
			m.slice(0, 10) < date ? -1 : m.slice(0, 10) > date ? 1440 : (parseMinutes(m.slice(11)) ?? 0);
		const before = v.availableFrom ? Math.max(0, Math.min(1440, at(v.availableFrom))) : 0;
		const after = v.availableUntil ? Math.max(0, Math.min(1440, at(v.availableUntil))) : 1440;
		return { before: before > 0 ? before : null, after: after < 1440 ? after : null };
	};
	const rental = (v: Vehicle) =>
		[
			v.availableFrom && `ab ${momentLabel(v.availableFrom)}`,
			v.availableUntil && `bis ${momentLabel(v.availableUntil)}`
		]
			.filter(Boolean)
			.join(', ');
	const hatch =
		'background: repeating-linear-gradient(135deg, color-mix(in oklab, var(--color-base-content) 14%, transparent) 0 2px, transparent 2px 7px)';
	const without = $derived(shuttles.filter((s) => s.vehicleId == null).length);
	const hhmm = formatMinutes;
</script>

{#snippet label(
	t: { s: ScheduleItem; start: number; full: boolean; clash: boolean; out: boolean },
	seats: number
)}
	<span class="tabular-nums">{hhmm(t.start)}</span>
	{t.s.locationLabel ?? t.s.title}, <span class="tabular-nums">{riding(t.s)}/{seats}</span>
	{#if t.full}<span class="font-semibold">überbucht</span>{/if}{#if t.clash}<span
			class="font-semibold"
		>
			zeitgleich mit einer anderen Fahrt
		</span>{/if}{#if t.out}<span class="font-semibold"> Fahrzeug dann nicht verfügbar</span>{/if}
{/snippet}

{#snippet fields(
	v: {
		name: string;
		seats: number;
		plate: string | null;
		availableFrom: string | null;
		availableUntil: string | null;
		icon: Icon;
	},
	onchange?: () => void,
	label = '',
	oninput?: () => void
)}
	<label class="flex items-center gap-1.5">
		<VehicleIcon vehicle={v} class="text-lg" />
		<select
			class="select select-sm min-w-0 flex-1"
			aria-label="Symbol{label}"
			bind:value={v.icon}
			{onchange}
			{oninput}
		>
			{#each Object.entries(VEHICLE_ICONS) as [id, name] (id)}<option value={id}>
					{name}
				</option>{/each}
		</select>
	</label>
	<input
		class="input input-sm w-full"
		placeholder="Name, z. B. Bus 1"
		aria-label="Name{label}"
		bind:value={v.name}
		{onchange}
		{oninput}
	/>
	<input
		class="input input-sm w-full"
		type="number"
		min="1"
		max="99"
		aria-label="Sitzplätze{label}"
		bind:value={v.seats}
		{onchange}
		{oninput}
	/>
	<input
		class="input input-sm w-full"
		placeholder="Kennzeichen"
		aria-label="Kennzeichen{label}"
		bind:value={v.plate}
		{onchange}
		{oninput}
	/>
	<input
		class="input input-sm w-full"
		type="datetime-local"
		aria-label="Verfügbar ab{label}"
		bind:value={v.availableFrom}
		{onchange}
		{oninput}
	/>
	<input
		class="input input-sm w-full"
		type="datetime-local"
		aria-label="Verfügbar bis{label}"
		bind:value={v.availableUntil}
		{onchange}
		{oninput}
	/>
{/snippet}

<div class="flex flex-col gap-4">
	<div class="flex flex-wrap items-center gap-3">
		<p class="text-base-content/75 max-w-prose flex-1 text-sm">
			{#if !list.length}Noch keine Fahrzeuge. Mit Fahrzeugen siehst du hier, wann welches unterwegs
				ist und ob die Plätze reichen.
			{:else}Alle Eingeteilten brauchen einen Platz, auch wer fährt. {without
					? `${without} ${without === 1 ? 'Fahrt' : 'Fahrten'} an diesem Tag ohne Fahrzeug.`
					: ''}{/if}
		</p>
		{#if list.length}<a
				class="btn btn-outline btn-sm"
				href="/druck?event={eventId}&art=fahrzeug"
				target="_blank"
				rel="noopener"
			>
				<i class="ph-duotone ph-printer" aria-hidden="true"></i> Fahrzeugpläne drucken
			</a>{/if}
		{#if canEdit}
			<button
				class="btn btn-sm {editing || !list.length ? 'btn-primary' : 'btn-outline'}"
				onclick={() => (editing = !editing)}
				aria-pressed={editing}
			>
				<i class={editing ? 'ph-bold ph-check' : 'ph-duotone ph-pencil-simple'} aria-hidden="true"
				></i>
				{editing ? 'Fertig' : 'Fahrzeuge bearbeiten'}
			</button>
		{/if}
	</div>

	{#if editing && canEdit}
		<p class="text-base-content/75 -mt-2 max-w-prose text-sm">
			Verfügbar ab/bis: wann das Fahrzeug da ist, z. B. der Mietzeitraum. Leer heißt immer
			verfügbar.
		</p>
		<!-- Auf dem Handy seitlich scrollen -->
		<div class="overflow-x-auto pb-1">
			<div
				class="grid max-w-6xl min-w-[52rem] grid-cols-[8.5rem_minmax(0,1fr)_4.5rem_minmax(0,0.8fr)_minmax(0,1fr)_minmax(0,1fr)_2rem] items-center gap-2"
			>
				<span class="text-base-content/70 text-xs">Symbol</span>
				<span class="text-base-content/70 text-xs">Name</span><span
					class="text-base-content/70 text-xs"
				>
					Plätze
				</span><span class="text-base-content/70 text-xs">Kennzeichen</span><span
					class="text-base-content/70 text-xs"
				>
					Verfügbar ab
				</span><span class="text-base-content/70 text-xs">Verfügbar bis</span><span></span>
				{#each list as v (v.id)}
					{@render fields(
						v,
						() => save(v),
						` von ${v.name}`,
						() => (typing = v.id)
					)}
					<button
						class="btn btn-ghost btn-sm btn-square text-danger"
						onclick={() => remove(v)}
						aria-label="{v.name} löschen"
						title="Löschen"
					>
						<i class="ph-bold ph-x" aria-hidden="true"></i>
					</button>
				{/each}
				{@render fields(draft, undefined, ', neues Fahrzeug')}
				<button
					class="btn btn-outline btn-sm btn-square"
					onclick={add}
					disabled={!draft.name.trim()}
					aria-label="Fahrzeug hinzufügen"
					title="Hinzufügen"
				>
					<i class="ph-bold ph-plus" aria-hidden="true"></i>
				</button>
			</div>
		</div>
	{:else if list.length && !rows.length}
		<p class="text-sm">An diesem Tag passt kein Fahrzeug zur Suche.</p>
	{:else if list.length}
		{#if date}<VehicleChart
				vehicles={list}
				shown={new Set(rows.map((r) => r.v.id))}
				trips={allTrips}
				{date}
				{index}
				range={[from, to]}
				{now}
			/>{/if}
		<div class="grid gap-x-4 sm:grid-cols-[minmax(7rem,12rem)_minmax(0,1fr)]">
			<span></span>
			<div class="text-base-content/60 relative h-5 text-xs tabular-nums" aria-hidden="true">
				{#each hours as h (h)}<span class="absolute -translate-x-1/2" style:left={pct(h * 60)}>
						{h % 24}
					</span>{/each}
			</div>
			{#each rows as { v, trips } (v.id)}
				{@const b = blocked(v)}
				<div class="border-base-300/70 flex flex-col justify-center border-t py-2">
					<span class="truncate font-semibold">
						<VehicleIcon vehicle={v} class="mr-1" /><FilterLink kind="f" id={v.id}>
							{v.name}
						</FilterLink>
					</span>
					<span class="text-base-content/70 truncate text-sm">
						{seatsLabel(v.seats)}{v.plate ? `, ${v.plate}` : ''}
					</span>
					{#if rental(v)}<span class="text-base-content/70 truncate text-sm">{rental(v)}</span>{/if}
				</div>
				<div class="border-base-300/70 relative border-t py-2 max-sm:border-t-0 max-sm:pt-0">
					<div class="bg-base-200 relative h-9 overflow-hidden">
						{#each hours as h (h)}<span
								class="bg-base-300 absolute inset-y-0 w-px"
								style:left={pct(h * 60)}
								aria-hidden="true"
							></span>{/each}
						{#if b.before != null}<span
								class="absolute inset-y-0 left-0"
								style="{hatch}; width: {pct(Math.max(from, b.before))}"
								title="nicht verfügbar"
								aria-hidden="true"
							></span>{/if}
						{#if b.after != null}<span
								class="absolute inset-y-0 right-0"
								style="{hatch}; left: {pct(Math.min(to, Math.max(from, b.after)))}"
								title="nicht verfügbar"
								aria-hidden="true"
							></span>{/if}
						{#each trips as t (t.s.id)}
							{@const bad = t.full || t.clash || t.out}
							{@const text = `${hhmm(t.start)}–${hhmm(t.end)} ${t.s.locationLabel ?? t.s.title}: ${riding(t.s)} von ${count(v.seats, 'Platz', 'Plätzen')}${t.full ? ', überbucht' : ''}${t.clash ? ', zur gleichen Zeit wie eine andere Fahrt' : ''}${t.out ? ', Fahrzeug dann nicht verfügbar' : ''}`}
							{@const cls = `absolute inset-y-1 min-w-1 ${bad ? 'bg-error' : 'bg-base-content/50'} ${t.dim ? 'opacity-30' : ''}`}
							<span
								class={cls}
								style:left={pct(t.start)}
								style:width="calc({pct(t.end)} - {pct(t.start)})"
								title={text}
								aria-hidden="true"
							></span>
						{/each}
					</div>
					{#if trips.length}
						<ul class="mt-1.5 flex flex-wrap gap-x-4 gap-y-1 text-sm">
							{#each trips as t (t.s.id)}
								{@const bad = t.full || t.clash || t.out}
								{@const gap = missing.get(t.s.id)}
								{#if gap}
									<li class="text-caution flex flex-wrap items-center gap-x-2" title={gap.text}>
										<span>
											<i class="ph-fill ph-warning" aria-hidden="true"></i> Leerfahrt fehlt{gap.at
												? `: steht in ${gap.at}`
												: ''}
										</span>
										{#if onTransfer}<button
												type="button"
												class="btn btn-outline btn-xs"
												onclick={() => onTransfer(gap.itemId)}
											>
												Leerfahrt anlegen
											</button>{/if}
									</li>
								{/if}
								<li
									class="{bad ? 'text-error' : ''} {searching && !t.dim
										? 'bg-warning/25 px-1 font-semibold'
										: ''}"
								>
									{#if onEditItem}
										<button
											type="button"
											class="link link-hover text-left"
											onclick={() => onEditItem(t.s)}
											title="Fahrt bearbeiten"
										>
											{@render label(t, v.seats)}
										</button>
									{:else}
										{@render label(t, v.seats)}
									{/if}
								</li>
							{/each}
						</ul>
					{:else}
						<span class="text-base-content/60 absolute inset-0 flex items-center px-3 text-sm">
							an diesem Tag frei
						</span>
					{/if}
				</div>
			{/each}
		</div>
	{/if}
</div>
