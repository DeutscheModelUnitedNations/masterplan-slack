<!--
	Startorte eines Tages: wer den Tag wo beginnt (z. B. im Hotel), nach Ort zusammengefasst. Geändert wird
	im Seitenpanel für beliebig viele Personen auf einmal, oder alles von einem anderen Tag übernommen.
	Ohne eigenen Startort gilt, wo die Person am Vortag aufgehört hat.
-->
<script lang="ts">
	import { client } from '#lib/api/rumbleClient/client.ts';
	import { act } from '#lib/api/call.ts';
	import { presentOn } from '#lib/presence.ts';
	import { locationPath, indexLocations } from '#lib/locations.ts';
	import { confirmDialog } from '#lib/utils/dialogs.svelte.ts';
	import { leavePanel } from '#lib/utils/panel.ts';
	import FilterLink from './FilterLink.svelte';
	import LocationPicker from './LocationPicker.svelte';
	import PeoplePicker from './PeoplePicker.svelte';
	import SidePanel from './SidePanel.svelte';
	import type { Group, Location, Person, ScheduleDay } from '#lib/types.ts';

	let {
		day,
		days,
		people,
		groups,
		locations,
		filter,
		canEdit,
		onChange,
		planned
	}: {
		day: ScheduleDay;
		days: ScheduleDay[];
		people: Person[];
		groups: Group[];
		locations: Location[];
		filter: (personId: number | null) => boolean;
		canEdit: boolean;
		onChange?: () => void;
		// Tagesbeginn laut Lagebild (ohne eigenen Startort: Ende des Vortags bzw. Start der ersten Fahrt)
		planned: Map<number, number | null>;
	} = $props();

	let starts = $state<Map<number, number>>(new Map());
	const index = $derived(indexLocations(locations));
	const here = (p: Person) => presentOn(p.presences, day.date);
	const inherited = $derived(
		days[0]?.id === day.id || !day.date ? 'Start der ersten Fahrt' : 'wie am Vortag'
	);

	async function load() {
		const rows = await client.query.dayStarts({
			__args: { dayId: day.id },
			personId: true,
			locationId: true
		});
		starts = new Map(rows.map((r) => [r.personId, r.locationId]));
	}
	$effect(() => {
		day.id;
		// Neu berechnet nach jedem Live-Signal: dann können sich auch die Startorte geändert haben.
		planned;
		load().catch(() => {});
	});

	// Nach Ort, die meisten zuerst; ohne bekannten Ort ganz oben, da fehlt etwas.
	const places = $derived.by(() => {
		const map = new Map<number | null, { own: Person[]; rest: Person[] }>();
		for (const p of people.filter((p) => filter(p.id) && here(p))) {
			const own = starts.get(p.id);
			const at = own ?? planned.get(p.id) ?? null;
			const place = map.get(at) ?? { own: [], rest: [] };
			(own != null ? place.own : place.rest).push(p);
			map.set(at, place);
		}
		const size = (p: { own: Person[]; rest: Person[] }) => p.own.length + p.rest.length;
		return [...map]
			.map(([id, p]) => ({ id, ...p, n: size(p) }))
			.sort((a, b) => Number(b.id == null) - Number(a.id == null) || b.n - a.n);
	});

	let form = $state<{ ids: Set<number>; locationId: number | null } | null>(null);
	let saving = $state(false);
	const snapshot = () => form && [form.locationId, ...[...form.ids].sort((a, b) => a - b)].join();
	let clean = $state<string | null>(null);
	async function open(ids: number[]) {
		if (!(await leavePanel())) return;
		const own = new Set(ids.map((id) => starts.get(id) ?? null));
		form = { ids: new Set(ids), locationId: own.size === 1 ? [...own][0] : null };
		clean = snapshot();
	}
	function toggle(id: number) {
		const ids = new Set(form!.ids);
		if (!ids.delete(id)) ids.add(id);
		form!.ids = ids;
	}
	function setPeople(ids: number[], on: boolean) {
		const next = new Set(form!.ids);
		for (const id of ids) on ? next.add(id) : next.delete(id);
		form!.ids = next;
	}
	async function save() {
		if (!form) return;
		saving = true;
		const ok = await act(() =>
			client.mutate.setDayStarts({
				__args: { dayId: day.id, personIds: [...form!.ids], locationId: form!.locationId }
			})
		);
		saving = false;
		if (!ok) return;
		form = null;
		await load();
		onChange?.();
	}

	async function copy(select: HTMLSelectElement) {
		const from = days.find((d) => d.id === Number(select.value));
		select.value = '';
		if (
			!from ||
			!(await confirmDialog({
				title: `Alle Startorte dieses Tages durch die von „${from.label}“ ersetzen?`,
				confirmLabel: 'Ersetzen',
				danger: true
			}))
		)
			return;
		if (
			await act(() =>
				client.mutate.copyDayStarts({ __args: { fromDayId: from.id, toDayId: day.id } })
			)
		) {
			await load();
			onChange?.();
		}
	}
</script>

{#snippet names(list: Person[])}
	<ul class="-mx-1.5 gap-x-4 [column-width:11rem]">
		{#each list as p (p.id)}
			<li class="break-inside-avoid">
				{#if canEdit}
					<button
						class="hover:bg-base-300/60 w-full cursor-pointer truncate px-1.5 py-1 text-left text-sm"
						onclick={() => open([p.id])}
						title="Startort von {p.name} ändern"
					>
						{p.name}
					</button>
				{:else}
					<span class="block truncate px-1.5 py-1 text-sm">
						<FilterLink kind="p" id={p.id}>{p.name}</FilterLink>
					</span>
				{/if}
			</li>
		{/each}
	</ul>
{/snippet}

<div class="flex flex-wrap items-center gap-x-6 gap-y-3">
	<p class="text-base-content/75 max-w-prose flex-1 basis-80 text-sm">
		Wo jede Person den Tag beginnt. Wer keinen eigenen Startort hat, beginnt dort, wo der Vortag
		geendet hat, sonst am Start der ersten Fahrt.
	</p>
	{#if canEdit}
		<div class="flex flex-wrap gap-2">
			{#if days.length > 1}
				<select
					class="select select-sm w-auto"
					onchange={(e) => copy(e.currentTarget)}
					aria-label="Startorte von einem anderen Tag übernehmen"
				>
					<option value="">Von anderem Tag übernehmen…</option>
					{#each days.filter((d) => d.id !== day.id) as d (d.id)}<option value={d.id}>
							{d.label}
						</option>{/each}
				</select>
			{/if}
			<button class="btn btn-primary btn-sm" onclick={() => open([])}>
				<i class="ph-duotone ph-map-pin" aria-hidden="true"></i> Startort festlegen
			</button>
		</div>
	{/if}
</div>

<div class="flex flex-col">
	{#each places as place (place.id)}
		<section
			class="border-base-300 grid gap-x-8 gap-y-3 border-t py-4 sm:grid-cols-[14rem_minmax(0,1fr)]"
		>
			<div
				class="flex items-baseline justify-between gap-3 self-start sm:flex-col sm:justify-start sm:gap-0"
			>
				<h2 class="text-lg font-bold {place.id == null ? 'text-caution' : ''}">
					<FilterLink kind="o" id={place.id}>
						{locationPath(place.id, index) ?? 'Kein Startort bekannt'}
					</FilterLink>
				</h2>
				<span class="text-base-content/75 text-sm">
					{place.n}
					{place.n === 1 ? 'Person' : 'Personen'}
				</span>
			</div>
			<div class="flex min-w-0 flex-col gap-3">
				{#if place.own.length}
					<div>
						<h3 class="text-sm font-bold">Für diesen Tag festgelegt</h3>
						{@render names(place.own)}
					</div>
				{/if}
				{#if place.rest.length}
					<div>
						{#if place.id != null}<h3 class="text-base-content/75 text-sm">{inherited}</h3>{/if}
						{@render names(place.rest)}
					</div>
				{/if}
			</div>
		</section>
	{:else}
		<p class="text-base-content/70 text-sm">Niemand gefunden.</p>
	{/each}
</div>

{#if form}
	<SidePanel
		title="Startort festlegen"
		subtitle={day.label}
		dirty={snapshot() !== clean}
		onClose={() => (form = null)}
	>
		<div class="flex flex-col gap-1">
			<span class="text-sm font-bold">Startort</span>
			<LocationPicker
				{locations}
				bind:value={form.locationId}
				noneLabel="Kein eigener ({inherited})"
				label="Startort"
			/>
		</div>
		<PeoplePicker
			{people}
			{groups}
			selected={form.ids}
			onToggle={toggle}
			onSet={setPeople}
			availabilityOf={(p) => (here(p) ? 'here' : 'away')}
		/>
		{#snippet footer()}
			<button class="btn btn-primary" onclick={save} disabled={!form?.ids.size || saving}>
				{form?.ids.size
					? `Für ${form.ids.size} ${form.ids.size === 1 ? 'Person' : 'Personen'} speichern`
					: 'Speichern'}
			</button>
			<button class="btn btn-ghost" onclick={leavePanel}>Abbrechen</button>
		{/snippet}
	</SidePanel>
{/if}
