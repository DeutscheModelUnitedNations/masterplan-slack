<!--
	Startorte eines Tages: wo jede Person den Tag beginnt (z.B. ihr Hotel). Für ganze Gruppen setzen,
	je Person anpassen, oder von einem anderen Tag kopieren. Ohne Startort gilt, wo die Person am
	Vortag aufgehört hat.
-->
<script lang="ts">
	import { client } from '$lib/api/rumbleClient/client';
	import { act } from '$lib/api/call';
	import { locationTree } from '$lib/locations';
	import type { Group, Location, Person, ScheduleDay } from '$lib/types';

	let {
		day,
		days,
		people,
		groups,
		locations,
		canEdit,
		onChange
	}: {
		day: ScheduleDay;
		days: ScheduleDay[];
		people: Person[];
		groups: Group[];
		locations: Location[];
		canEdit: boolean;
		onChange?: () => void;
	} = $props();

	let starts = $state<Map<number, number>>(new Map());
	let bulkGroup = $state<number | 'all' | null>(null);
	let bulkLocation = $state<number | null>(null);
	let copyFrom = $state<number | null>(null);
	let filter = $state('');
	const tree = $derived(locationTree(locations));
	const indent = (depth: number) => '  '.repeat(depth);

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
	<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">Startorte · {day.label}</h2>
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
			<select class="select select-bordered select-sm" bind:value={bulkLocation} aria-label="Startort">
				<option value={null}>Startort…</option>
				{#each tree as { loc, depth } (loc.id)}<option value={loc.id}>{indent(depth)}{loc.name}</option>{/each}
			</select>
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
					<select
						class="select select-xs w-48"
						value={starts.get(p.id) ?? ''}
						aria-label="Startort von {p.name}"
						onchange={(e) => {
							const v = (e.target as HTMLSelectElement).value;
							set([p.id], v ? Number(v) : null);
						}}
					>
						<option value="">— wie Vortag —</option>
						{#each tree as { loc, depth } (loc.id)}<option value={loc.id}>{indent(depth)}{loc.name}</option>{/each}
					</select>
				{:else}
					<span class="text-base-content/60">{locations.find((l) => l.id === starts.get(p.id))?.name ?? '— wie Vortag —'}</span>
				{/if}
			</div>
		{:else}
			<p class="text-base-content/60 text-sm">Keine Personen.</p>
		{/each}
	</div>
</section>
