<!--
	Suche über alles in einer Veranstaltung (Strg + K): Personen, Gruppen, Orte, Fahrzeuge und die
	Programmpunkte aller Tage. Ein Treffer öffnet den Eintrag selbst; wer ihn dort nicht öffnen darf,
	landet im gefilterten Ablaufplan. Tastatur: ↑↓, Enter, Esc.
-->
<script lang="ts">
	import { onMount } from 'svelte';
	import { goto } from '$app/navigation';
	import { KINDS as ITEM_KINDS, kindOf } from '#lib/dayGrid.ts';
	import { fetchVehicles } from '#lib/api/places.ts';
	import { fetchDays, fetchItems } from '#lib/api/schedule.ts';
	import { indexLocations, locationPath } from '#lib/locations.ts';
	import type { Permission } from '#lib/permissions.ts';
	import { search, type Entry, type HitKind } from '#lib/search.ts';
	import {
		timeLabel,
		vehicleLabel,
		type Group,
		type Location,
		type Person,
		type ScheduleDay,
		type ScheduleItem,
		type Vehicle,
		seatsLabel
	} from '#lib/types.ts';
	import { param } from '#lib/utils/url.svelte.ts';

	let {
		eventId,
		eventName,
		people,
		groups,
		locations,
		allowed,
		onClose
	}: {
		eventId: number;
		eventName: string;
		people: Person[];
		groups: Group[];
		locations: Location[];
		allowed: (perm: Permission) => boolean;
		onClose: () => void;
	} = $props();

	const id = $props.id();
	let query = $state('');
	let active = $state(0);
	let days = $state.raw<{ day: ScheduleDay; items: ScheduleItem[] }[]>([]);
	let vehicles = $state.raw<Vehicle[]>([]);
	let phase = $state<'loading' | 'ready' | 'failed'>('loading');

	// ponytail: eine Abfrage je Tag; eine eigene Such-Abfrage, falls Veranstaltungen sehr lang werden
	onMount(async () => {
		if (!allowed('schedule.read')) return void (phase = 'ready');
		fetchVehicles(eventId).then(
			(v) => (vehicles = v),
			() => {}
		);
		try {
			days = await Promise.all(
				(await fetchDays(eventId)).map(async (day) => ({
					day,
					items: await fetchItems(day.id, locations)
				}))
			);
			phase = 'ready';
		} catch {
			phase = 'failed';
		}
	});

	const index = $derived(indexLocations(locations));
	function link(view: string, extra: Record<string, string | number>, tag = param('tag')) {
		const q = new URLSearchParams({ event: String(eventId) });
		if (tag) q.set('tag', tag);
		for (const [k, v] of Object.entries(extra)) q.set(k, String(v));
		return `/${view}?${q}`;
	}
	// Der Eintrag selbst oder, ohne das Recht dafür, der danach gefilterte Ablaufplan
	const target = (perm: Permission, view: string, key: string, entry: number) =>
		allowed(perm)
			? link(view, { offen: entry })
			: allowed('schedule.read')
				? link('ablauf', { filter: `${key}${entry}` })
				: null;
	const entries = $derived<Entry[]>(
		[
			...people.map((p) => ({
				kind: 'person' as const,
				id: p.id,
				name: p.name,
				note: '',
				href: target('people.edit', 'personen', 'p', p.id)
			})),
			...groups.map((g) => ({
				kind: 'group' as const,
				id: g.id,
				name: g.name,
				note: `${g.personIds.length} ${g.personIds.length === 1 ? 'Person' : 'Personen'}`,
				href: target('groups.read', 'gruppen', 'g', g.id)
			})),
			...locations.map((l) => ({
				kind: 'place' as const,
				id: l.id,
				name: l.name,
				note: (l.parentId != null && locationPath(l.parentId, index)) || '',
				href: target('locations.read', 'orte', 'o', l.id)
			})),
			...vehicles.map((v) => ({
				kind: 'vehicle' as const,
				id: v.id,
				name: vehicleLabel(v),
				note: seatsLabel(v.seats),
				href: allowed('shuttles.read')
					? link('lage', { ansicht: 'fahrplan', filter: `f${v.id}` })
					: link('ablauf', { filter: `f${v.id}` })
			})),
			...days.flatMap(({ day, items }) =>
				items.map((i) => ({
					kind: 'item' as const,
					id: i.id,
					name: i.title,
					note: [day.label, timeLabel(i), i.locationLabel].filter(Boolean).join(', '),
					icon: ITEM_KINDS[kindOf(i)].icon,
					color: ITEM_KINDS[kindOf(i)].color,
					more: i.vehicle ? vehicleLabel(i.vehicle) : '',
					href: link('ablauf', { offen: i.id }, String(day.id))
				}))
			)
		].filter((e): e is typeof e & { href: string } => e.href != null)
	);

	const KINDS: { kind: HitKind; title: string; icon: string; most: number }[] = [
		{ kind: 'person', title: 'Personen', icon: 'ph-user', most: 5 },
		{ kind: 'group', title: 'Gruppen', icon: 'ph-users-three', most: 5 },
		{ kind: 'place', title: 'Orte', icon: 'ph-map-pin', most: 5 },
		{ kind: 'vehicle', title: 'Fahrzeuge', icon: 'ph-van', most: 5 },
		{ kind: 'item', title: 'Programmpunkte', icon: 'ph-calendar-dots', most: 20 }
	];
	const found = $derived(search(entries, query));
	const sections = $derived.by(() => {
		let from = 0;
		return KINDS.flatMap((k) => {
			const all = found.filter((e) => e.kind === k.kind);
			if (!all.length) return [];
			const hits = all.slice(0, k.most);
			const section = { ...k, hits, from, rest: all.length - hits.length };
			from += hits.length;
			return [section];
		});
	});
	const flat = $derived(sections.flatMap((s) => s.hits));

	function go(entry: Entry | undefined) {
		if (!entry) return;
		onClose();
		// Ungespeichertes im offenen Panel fragt SidePanel ab (und bricht den Wechsel dann erst einmal ab)
		goto(entry.href).catch(() => {});
	}
	function onkeydown(e: KeyboardEvent) {
		if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
			active = Math.max(0, Math.min(flat.length - 1, active + (e.key === 'ArrowDown' ? 1 : -1)));
			document.getElementById(`${id}-${active}`)?.scrollIntoView({ block: 'nearest' });
		} else if (e.key === 'Enter') go(flat[active]);
		else return;
		e.preventDefault();
	}
	function modal(node: HTMLDialogElement) {
		node.showModal();
		return () => node.close();
	}
</script>

<dialog
	{@attach modal}
	class="modal"
	aria-label="Suche"
	oncancel={(e) => {
		e.preventDefault();
		onClose();
	}}
>
	<div
		class="modal-box mt-4 flex max-h-[min(40rem,85dvh)] max-w-xl flex-col self-start overflow-hidden p-0 sm:mt-[10vh]"
	>
		<div class="border-base-300 flex items-center gap-3 border-b px-4">
			<i class="ph-bold ph-magnifying-glass opacity-60" aria-hidden="true"></i>
			<!-- svelte-ignore a11y_autofocus -->
			<input
				bind:value={query}
				autofocus
				type="text"
				role="combobox"
				autocomplete="off"
				spellcheck="false"
				enterkeyhint="go"
				class="h-14 min-w-0 flex-1 bg-transparent text-base outline-none"
				placeholder="In {eventName} suchen"
				aria-label="In {eventName} suchen"
				aria-expanded={flat.length > 0}
				aria-controls="{id}-list"
				aria-activedescendant={flat.length ? `${id}-${active}` : undefined}
				oninput={() => (active = 0)}
				{onkeydown}
			/>
			<button
				type="button"
				class="btn btn-ghost btn-sm btn-square"
				onclick={onClose}
				aria-label="Suche schließen"
			>
				<i class="ph-bold ph-x" aria-hidden="true"></i>
			</button>
		</div>
		<div class="overflow-y-auto">
			<div id="{id}-list" role="listbox" aria-label="Treffer">
				{#each sections as s (s.kind)}
					<div role="group" aria-label={s.title} class="py-2">
						<p class="text-base-content/75 px-4 py-1 text-sm font-bold" aria-hidden="true">
							{s.title}
						</p>
						{#each s.hits as e, n (e.id)}
							{@const i = s.from + n}
							<!-- Tastatur läuft über das Feld (aria-activedescendant) -->
							<!-- svelte-ignore a11y_click_events_have_key_events -->
							<div
								id="{id}-{i}"
								role="option"
								tabindex="-1"
								aria-selected={i === active}
								class="flex min-h-11 cursor-pointer items-center gap-3 px-4 py-1.5 {i === active
									? 'bg-base-200'
									: ''}"
								onmousemove={() => (active = i)}
								onclick={() => go(e)}
							>
								{#if e.color}<span
										class="-mr-1 w-1.5 self-stretch rounded-full"
										style:background={e.color}
										aria-hidden="true"
									></span>{/if}
								<i class="ph-duotone {e.icon ?? s.icon} text-lg" aria-hidden="true"></i>
								<span class="flex min-w-0 flex-col leading-snug">
									<span class="font-bold break-words">{e.name}</span>
									{#if e.note}<span class="text-base-content/75 text-sm break-words">
											{e.note}
										</span>{/if}
								</span>
							</div>
						{/each}
						{#if s.rest}<p class="text-base-content/75 px-4 py-1 text-sm" aria-hidden="true">
								und {s.rest} weitere
							</p>{/if}
					</div>
				{/each}
			</div>
			<p role="status" class="text-base-content/75 px-4 text-sm {flat.length ? '' : 'py-4'}">
				{#if phase === 'failed'}
					Die Programmpunkte ließen sich nicht laden. Schließe die Suche und öffne sie noch einmal.
				{:else if !query.trim()}
					Finde Personen, Gruppen, Orte, Fahrzeuge und Programmpunkte an allen Tagen.
				{:else if !flat.length}
					{phase === 'loading'
						? 'Lädt …'
						: `Nichts gefunden für „${query.trim()}“. Agenda hat zweimal nachgeblättert.`}
				{/if}
			</p>
		</div>
	</div>
	<button
		type="button"
		class="modal-backdrop"
		tabindex="-1"
		aria-label="Suche schließen"
		onclick={onClose}
	></button>
</dialog>
