<!--
	Fahrt auf Fahrzeuge aufteilen (im Programmpunkt-Dialog). Vorschlag aus planSplit (#lib/shuttles):
	Fahrer*innen zuerst, Gruppen zusammen; danach je Person umsetzbar. „Aufteilen“ legt je Fahrzeug eine
	Teilfahrt an (services/split.ts).
-->
<script lang="ts">
	import { change } from '#lib/api/raw.ts';
	import { untrack } from 'svelte';
	import { act } from '#lib/api/call.ts';
	import { planSplit, splitBase, type SplitMode, type SplitPart } from '#lib/shuttles.ts';
	import Segmented from './Segmented.svelte';
	import type { Group, Person, ScheduleItem, Vehicle } from '#lib/types.ts';
	import Menu from './Menu.svelte';

	let {
		item,
		people,
		groups,
		vehicles,
		hint,
		lastDrivers,
		onDone,
		onCancel
	}: {
		item: ScheduleItem;
		people: Person[];
		groups: Group[];
		vehicles: Vehicle[];
		hint: (vehicleId: number) => string;
		lastDrivers: Map<number, number[]>;
		onDone: () => void;
		onCancel: () => void;
	} = $props();

	const riders = untrack(() => item.personIds);
	const person = (id: number) => people.find((p) => p.id === id);
	const noDriving = untrack(() => new Set(people.filter((p) => p.noDriving).map((p) => p.id)));
	let chosen = $state<number[]>(untrack(() => (item.vehicleId != null ? [item.vehicleId] : [])));
	let parts = $state<SplitPart[]>([]);
	let mode = $state<SplitMode>('even');
	// Neu verteilen, sobald sich Auswahl oder Art ändern (manuelles Umsetzen geht dann verloren)
	$effect(() => {
		const list = chosen.map((id) => vehicles.find((v) => v.id === id)!).filter(Boolean);
		const m = mode;
		parts = untrack(() =>
			planSplit(riders, list, { mode: m, drivers: item.driverIds, lastDrivers, noDriving, groups })
		);
	});
	const seats = $derived(
		chosen.reduce((n, id) => n + (vehicles.find((v) => v.id === id)?.seats ?? 0), 0)
	);
	const vehicleOf = (id: number) => vehicles.find((v) => v.id === id)!;
	// Fahrzeuge ohne Person: so lässt sich nicht aufteilen
	const empty = $derived(
		parts.filter((p) => !p.personIds.length).map((p) => vehicleOf(p.vehicleId).name)
	);
	const toggle = (id: number) =>
		(chosen = chosen.includes(id) ? chosen.filter((c) => c !== id) : [...chosen, id]);

	function move(p: number, to: number) {
		parts = parts.map((part) => ({
			...part,
			personIds:
				part.vehicleId === to
					? [...part.personIds.filter((x) => x !== p), p]
					: part.personIds.filter((x) => x !== p),
			driverIds: part.vehicleId === to ? part.driverIds : part.driverIds.filter((x) => x !== p)
		}));
	}
	const setDriver = (vehicleId: number, p: number | null) =>
		(parts = parts.map((part) =>
			part.vehicleId === vehicleId ? { ...part, driverIds: p == null ? [] : [p] } : part
		));

	let busy = $state(false);
	async function split() {
		busy = true;
		const ok = await act(() => change('splitTrip', { itemId: item.id, parts }));
		busy = false;
		if (ok) onDone();
	}
	const name = (id: number) => person(id)?.name ?? `#${id}`;
</script>

<div class="flex flex-col gap-5">
	<div class="flex items-start gap-3">
		<button
			type="button"
			class="btn btn-ghost btn-sm btn-square"
			onclick={onCancel}
			aria-label="Zurück zum Programmpunkt"
			title="Zurück"
		>
			<i class="fa-solid fa-arrow-left" aria-hidden="true"></i>
		</button>
		<div class="flex flex-col">
			<h3 class="text-lg font-bold">Auf Fahrzeuge aufteilen</h3>
			<p class="text-base-content/75 text-sm">
				„{splitBase(item.title)}“ mit {riders.length} Personen. Je Fahrzeug entsteht eine Teilfahrt „{splitBase(
					item.title
				)} (1/{Math.max(2, chosen.length)})“ …, die einzeln fährt.
			</p>
		</div>
	</div>

	<fieldset class="flex flex-col gap-1">
		<legend class="mb-1 text-sm font-bold">Fahrzeuge</legend>
		{#each vehicles as v (v.id)}
			{@const h = hint(v.id)}
			<label class="hover:bg-base-200 flex cursor-pointer items-center gap-3 px-2 py-1.5">
				<input
					type="checkbox"
					class="checkbox checkbox-sm checkbox-primary"
					checked={chosen.includes(v.id)}
					onchange={() => toggle(v.id)}
				/>
				<span class="flex-1">
					{v.name} <span class="text-base-content/70">{v.seats} Plätze</span>
				</span>
				{#if h}<span class="text-caution text-xs">{h}</span>{/if}
			</label>
		{/each}
	</fieldset>

	<p
		class="text-sm {seats && seats < riders.length ? 'text-caution' : 'text-base-content/75'}"
		role="status"
	>
		{riders.length} Personen, {seats} Plätze{seats && seats < riders.length
			? `: ${riders.length - seats} zu wenig, die Fahrzeuge werden überbucht`
			: ''}.
		{#if chosen.length < 2}Wähle mindestens zwei Fahrzeuge.{/if}
	</p>

	{#if parts.length >= 2}
		<div class="flex flex-wrap items-center gap-x-3 gap-y-1">
			<span class="text-sm font-bold">Verteilen</span>
			<Segmented
				label="Verteilen"
				bind:value={mode}
				options={[
					{ id: 'even', label: 'Gleichmäßig' },
					{ id: 'small', label: 'Kleine zuerst' },
					{ id: 'large', label: 'Große zuerst' }
				]}
			/>
		</div>
		<div class="grid gap-3 sm:grid-cols-2">
			{#each parts as part (part.vehicleId)}
				{@const v = vehicleOf(part.vehicleId)}
				{@const full = part.personIds.length > v.seats}
				<section class="border-base-300 flex flex-col gap-2 border p-3" aria-label={v.name}>
					<header class="flex flex-col gap-1">
						<span class="flex items-baseline justify-between gap-2">
							<strong class="truncate">{v.name}</strong>
							<span
								class="text-sm tabular-nums {full
									? 'text-error font-semibold'
									: 'text-base-content/75'}"
							>
								{part.personIds.length}/{v.seats}
							</span>
						</span>
						<span class="bg-base-200 block h-1.5 overflow-hidden" aria-hidden="true">
							<span
								class="block h-full {full ? 'bg-error' : 'bg-primary'}"
								style:width="{Math.min(100, (part.personIds.length / v.seats) * 100)}%"
							></span>
						</span>
					</header>
					<label class="flex items-center gap-2 text-sm">
						<i
							class="fa-solid fa-steering-wheel {part.driverIds.some((d) => noDriving.has(d))
								? 'text-error'
								: ''}"
							aria-hidden="true"
						></i>
						<span class="sr-only">Am Steuer von {v.name}</span>
						<select
							class="select select-sm flex-1"
							value={part.driverIds[0] ?? null}
							onchange={(e) =>
								setDriver(v.id, e.currentTarget.value ? Number(e.currentTarget.value) : null)}
						>
							<option value={null}>Niemand am Steuer</option>
							{#each part.personIds as p (p)}<option value={p}>
									{name(p)}{noDriving.has(p) ? ' (kann/will nicht fahren)' : ''}
								</option>{/each}
						</select>
					</label>
					<ul class="flex flex-col">
						{#each [...part.driverIds, ...part.personIds.filter((p) => !part.driverIds.includes(p))] as p (p)}
							{@const drives = part.driverIds.includes(p)}
							<li class="border-base-300/70 flex items-center gap-2 border-t py-1 text-sm">
								<span class="min-w-0 flex-1 truncate {drives ? 'font-semibold' : ''}">
									{#if drives}<i
											class="fa-solid fa-steering-wheel mr-1 {noDriving.has(p) ? 'text-error' : ''}"
											title="fährt"
											aria-label="fährt"
										></i>{/if}{name(p)}
								</span>
								<Menu
									label="Fahrzeug für {name(p)} ändern"
									class="btn btn-ghost btn-xs btn-square text-primary"
								>
									{#snippet trigger()}<i class="fa-solid fa-right-left" aria-hidden="true"
										></i>{/snippet}
									{#each parts.filter((o) => o.vehicleId !== part.vehicleId) as o (o.vehicleId)}
										{@const ov = vehicleOf(o.vehicleId)}
										<li>
											<button type="button" onclick={() => move(p, o.vehicleId)}>
												<span class="flex-1">In {ov.name}</span>
												<span
													class="text-xs tabular-nums {o.personIds.length >= ov.seats
														? 'text-error'
														: 'text-base-content/70'}"
												>
													{o.personIds.length}/{ov.seats}
												</span>
											</button>
										</li>
									{/each}
								</Menu>
							</li>
						{/each}
					</ul>
				</section>
			{/each}
		</div>
	{/if}

	<div class="flex gap-2">
		<button
			type="button"
			class="btn btn-primary"
			onclick={split}
			disabled={busy || parts.length < 2 || empty.length > 0}
		>
			{#if busy}<span class="loading loading-spinner loading-sm"></span>{/if}
			In {parts.length >= 2 ? parts.length : ''} Fahrten aufteilen
		</button>
		<button type="button" class="btn btn-ghost" onclick={onCancel}>Abbrechen</button>
		{#if empty.length}<span class="text-base-content/70 self-center text-sm">
				Leer: {empty.join(', ')}. Abwählen oder jemanden umsetzen.
			</span>{/if}
	</div>
</div>
