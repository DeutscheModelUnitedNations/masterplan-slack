<!--
	Startorte eines Tages: wo jede Person den Tag beginnt (z.B. ihr Hotel). Für ganze Gruppen setzen,
	je Person anpassen, oder von einem anderen Tag kopieren. Ohne Startort gilt, wo die Person am
	Vortag aufgehört hat.
-->
<script lang="ts">
	import { client } from '$lib/api/rumbleClient/client';
	import { act } from '$lib/api/call';
	import { locationPath, indexLocations } from '$lib/locations';
	import LocationPicker from './LocationPicker.svelte';
	import type { Group, Location, Person, ScheduleDay } from '$lib/types';

	let {
		day,
		days,
		people,
		groups,
		locations,
		canEdit,
		onChange,
		planned = new Map(),
		bare = false
	}: {
		day: ScheduleDay;
		days: ScheduleDay[];
		people: Person[];
		groups: Group[];
		locations: Location[];
		canEdit: boolean;
		onChange?: () => void;
		// Tagesbeginn laut Lagebild (ohne eigenen Startort: Ende des Vortags bzw. Start der ersten Fahrt)
		planned?: Map<number, number | null>;
		// ohne eigene Überschrift (eingebettet, z.B. aufklappbar im Lagebild)
		bare?: boolean;
	} = $props();

	let starts = $state<Map<number, number>>(new Map());
	let bulkGroup = $state<number | 'all' | null>(null);
	let bulkLocation = $state<number | null>(null);
	let copyFrom = $state<number | null>(null);
	let filter = $state('');
	const index = $derived(indexLocations(locations));
	// Was ohne eigenen Startort gilt, mit dem Ort dazu.
	const isFirstDay = $derived(days[0]?.id === day.id);
	function fallback(personId: number) {
		const where = locationPath(planned.get(personId) ?? null, index);
		if (isFirstDay) return where ? `Start der 1. Fahrt: ${where}` : '— kein Startort —';
		return `wie Vortag: ${where ?? 'unbekannt'}`;
	}

	async function load() {
		const rows = await client.query.dayStarts({ __args: { dayId: day.id }, personId: true, locationId: true });
		starts = new Map(rows.map((r) => [r.personId, r.locationId]));
	}
	$effect(() => {
		day.id;
		load();
	});

	async function set(personIds: number[], locationId: number | null) {
		if (await act(() => client.mutate.setDayStarts({ __args: { dayId: day.id, personIds, locationId } }))) {
			await load();
			onChange?.();
		}
	}

	function bulkSet() {
		if (bulkGroup == null || bulkLocation == null) return;
		const ids = bulkGroup === 'all' ? people.map((p) => p.id) : (groups.find((g) => g.id === bulkGroup)?.personIds ?? []);
		set(ids, bulkLocation);
	}

	async function copy() {
		if (copyFrom == null) return;
		if (starts.size && !confirm('Alle Startorte dieses Tages durch die des anderen Tages ersetzen?')) return;
		if (await act(() => client.mutate.copyDayStarts({ __args: { fromDayId: copyFrom!, toDayId: day.id } }))) {
			await load();
			onChange?.();
		}
	}

	const shown = $derived(people.filter((p) => p.name.toLowerCase().includes(filter.toLowerCase())));
</script>

<section class="flex flex-col gap-3">
	{#if !bare}<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">Startorte · {day.label}</h2>{/if}
	<p class="text-base-content/60 -mt-1 text-sm">
		Wo jede Person den Tag beginnt. Ohne Startort gilt, wo sie am Vortag aufgehört hat, sonst der Start ihres ersten Shuttles.
	</p>

	{#if canEdit}
		<div class="flex flex-wrap items-end gap-2">
			<select class="select select-bordered select-sm" bind:value={bulkGroup} aria-label="Für wen">
				<option value={null}>Für Gruppe…</option>
				<option value="all">Alle Personen</option>
				{#each groups as g (g.id)}<option value={g.id}>{g.name} ({g.personIds.length})</option>{/each}
			</select>
			<span class="w-56"><LocationPicker {locations} bind:value={bulkLocation} placeholder="Startort…" size="sm" label="Startort" /></span>
			<button class="btn btn-outline btn-sm" onclick={bulkSet} disabled={bulkGroup == null || bulkLocation == null}>
				<i class="fa-solid fa-users"></i> Setzen
			</button>
			{#if days.length > 1}
				<span class="ml-auto"></span>
				<select class="select select-bordered select-sm" bind:value={copyFrom} aria-label="Von Tag kopieren">
					<option value={null}>Von Tag kopieren…</option>
					{#each days.filter((d) => d.id !== day.id) as d (d.id)}<option value={d.id}>{d.label}</option>{/each}
				</select>
				<button class="btn btn-outline btn-sm" onclick={copy} disabled={copyFrom == null}>
					<i class="fa-solid fa-copy"></i> Kopieren
				</button>
			{/if}
		</div>
	{/if}

	<input class="input input-bordered input-sm w-60" placeholder="Person filtern…" bind:value={filter} />
	<div class="grid max-h-96 grid-cols-1 gap-x-6 gap-y-1 overflow-auto sm:grid-cols-2">
		{#each shown as p (p.id)}
			<div class="flex items-center gap-2 text-sm">
				<span class="flex-1 truncate">{p.name}</span>
				{#if canEdit}
					<span class="w-48">
						<LocationPicker
							{locations}
							value={starts.get(p.id) ?? null}
							noneLabel={fallback(p.id)}
							size="xs"
							label="Startort von {p.name}"
							onchange={(id) => set([p.id], id)}
						/>
					</span>
				{:else}
					<span class="text-base-content/60">{locationPath(starts.get(p.id) ?? null, index) ?? fallback(p.id)}</span>
				{/if}
			</div>
		{:else}
			<p class="text-base-content/60 text-sm">Keine Personen.</p>
		{/each}
	</div>
</section>
