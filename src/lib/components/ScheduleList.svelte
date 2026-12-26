<!--
	Ein Tag als Liste: Uhrzeit, Punkt mit Ort, wer dabei ist. Heute mit Jetzt-Linie, Vergangenes tritt zurück.
	Genutzt im Ablaufplan (mit Personen und Warnungen) und in „Mein Plan“ (ohne; Fahrten als Karte über `shuttle`).
-->
<script lang="ts">
	import VehicleIcon from './VehicleIcon.svelte';
	import type { Snippet } from 'svelte';
	import { KINDS, kindOf } from '#lib/dayGrid.ts';
	import { availability } from '#lib/presence.ts';
	import { driversLabel, isShuttle } from '#lib/shuttles.ts';
	import { vehicleLabel, type Group, type Person, type ScheduleItem } from '#lib/types.ts';
	import { parseMinutes } from '#lib/utils/dates.ts';
	import { phaseOf, useNow } from '#lib/utils/now.svelte.ts';

	let {
		items,
		date = null,
		people = [],
		groups = [],
		warned = new Map(),
		openId = null,
		emptyMessage = 'Noch keine Programmpunkte.',
		onOpen,
		shuttle
	}: {
		items: ScheduleItem[];
		date?: string | null;
		// leer = keine Personenspalte
		people?: Person[];
		groups?: Group[];
		// itemId -> Warnungstexte
		warned?: Map<number, string[]>;
		// gerade im Seitenpanel geöffnet
		openId?: number | null;
		emptyMessage?: string;
		onOpen: (item: ScheduleItem) => void;
		shuttle?: Snippet<[ScheduleItem]>;
	} = $props();

	const now = useNow();
	const today = $derived(now.isToday(date));
	const untimed = $derived(items.filter((i) => parseMinutes(i.time) == null));
	const timed = $derived(
		items
			.filter((i) => parseMinutes(i.time) != null)
			.sort(
				(a, b) =>
					parseMinutes(a.time)! - parseMinutes(b.time)! || a.sortOrder - b.sortOrder || a.id - b.id
			)
	);
	// Die Jetzt-Linie steht vor dem ersten Punkt, der später beginnt.
	const nowAt = $derived.by(() => {
		if (!today) return -1;
		const i = timed.findIndex((x) => parseMinutes(x.time)! > now.minutes);
		return i < 0 ? timed.length : i;
	});

	const nameOf = $derived(new Map(people.map((p) => [p.id, p.name])));
	const same = (a: number[], b: Set<number>) => a.length === b.size && a.every((id) => b.has(id));
	// Personenspalte: genau alle oder genau eine Gruppe -> ihr Name, sonst die Personen selbst. Wer die ganze
	// Zeit fehlt, muss dafür nicht eingeteilt sein, und steht sonst ausgegraut da. Wer fährt, steht davor.
	function crew(item: ScheduleItem) {
		const presence = new Map(
			people.map((p) => [p.id, availability(p.presences, date, item.time, item.endTime)])
		);
		const there = (ids: number[]) => ids.filter((id) => presence.get(id) !== 'away');
		const assigned = new Set(item.personIds);
		const list = (ids: number[]) =>
			ids
				.map((id) => ({ id, name: nameOf.get(id) ?? '?', presence: presence.get(id) }))
				.sort((a, b) => a.name.localeCompare(b.name, 'de'));
		const all = people.map((p) => p.id);
		const label = !assigned.size
			? 'Niemand eingeteilt'
			: same(all, assigned)
				? 'Alle'
				: same(there(all), assigned)
					? 'Alle Anwesenden'
					: (
							groups.find((g) => same(g.personIds, assigned)) ??
							groups.find((g) => same(there(g.personIds), assigned))
						)?.name;
		const missing = item.personIds.length - there(item.personIds).length;
		// Vorne fett: am Steuer (Shuttle) bzw. verantwortlich (Termin), nie beides
		const lead = [...new Set([...item.driverIds, ...item.responsibleIds])];
		return {
			drivers: list(lead),
			label: label && missing ? `${label}, ${missing} abwesend` : label,
			rest: label ? [] : list(item.personIds.filter((id) => !lead.includes(id)))
		};
	}
</script>

{#snippet names(list: ReturnType<typeof crew>['rest'])}
	{#each list as p, i (p.id)}{#if i}{', '}{/if}<span
			class={p.presence === 'away' ? 'opacity-50' : ''}
			title={p.presence === 'away' ? `${p.name} ist abwesend` : undefined}
		>
			{p.name}{#if p.presence === 'away'}<span class="sr-only">
					(abwesend)
				</span>{:else if p.presence === 'partly'}<i
					role="img"
					class="ph-duotone ph-clock text-caution ml-0.5 text-xs"
					title="{p.name} ist nur teilweise anwesend"
					aria-label="nur teilweise anwesend"
				></i>{/if}
		</span>{/each}
{/snippet}

{#snippet nowLine()}
	<li
		id="jetzt"
		class="flex scroll-mt-40 items-center gap-3 py-0.5"
		aria-label="Jetzt, {now.label}"
	>
		<span class="text-danger w-14 shrink-0 text-right text-sm font-bold tabular-nums">
			{now.label}
		</span>
		<span class="bg-error h-0.5 w-full rounded-full" aria-hidden="true"></span>
	</li>
{/snippet}

{#snippet row(item: ScheduleItem)}
	{@const phase = today ? phaseOf(item, now.minutes) : null}
	{@const open = item.id === openId}
	{@const warnings = warned.get(item.id)}
	<li class="border-base-300/70 border-b">
		{#if shuttle && isShuttle(item)}
			<div class="py-3 {phase === 'past' && item.arrivedAt ? 'opacity-60' : ''}">
				{@render shuttle(item)}
			</div>
		{:else}
			<button
				type="button"
				class="hover:bg-base-200 grid w-full cursor-pointer grid-cols-[3.5rem_1fr] gap-x-3 py-2 pr-3 text-left
				       {people.length ? 'md:grid-cols-[3.5rem_minmax(0,3fr)_minmax(0,2fr)]' : ''}
				       {open ? 'bg-base-200' : phase === 'current' ? 'bg-error/10' : ''}"
				aria-current={phase === 'current' ? 'time' : undefined}
				onclick={() => onOpen(item)}
			>
				<span class="row-span-2 text-right tabular-nums md:row-span-1">
					{#if item.time}
						<span
							class="block leading-6 font-bold {phase === 'past' ? 'text-base-content/60' : ''}"
						>
							{item.time}
						</span>
						{#if item.endTime}<span class="text-base-content/65 block text-xs">
								bis {item.endTime}
							</span>{/if}
					{:else}
						<span class="text-base-content/65 block text-xs leading-6">ohne Zeit</span>
					{/if}
				</span>
				<span
					class="relative flex min-w-0 flex-col pl-4 {phase === 'past'
						? 'text-base-content/60'
						: ''}"
				>
					<!-- Die Pille: Farbe der Art, wie im Kalender; geöffnet breiter -->
					<span
						aria-hidden="true"
						class="absolute inset-y-0.5 left-0 rounded-full {open ? 'w-2.5' : 'w-1.5'} {phase ===
						'past'
							? 'opacity-50'
							: ''}"
						style:background={KINDS[kindOf(item)].color}
					></span>
					<span class="leading-6 break-words">
						{#if isShuttle(item)}<i
								role="img"
								class="ph-duotone ph-van mr-1"
								title="Shuttle"
								aria-label="Shuttle"
							></i>{/if}
						{#if item.info || item.chore}<span class="badge badge-ghost badge-sm mr-1">
								{item.info ? 'Hinweis' : 'Aufgabe'}
							</span>{/if}
						<span class={item.info ? '' : 'font-medium'}>{item.title}</span>
						{#if warnings}<i
								role="img"
								class="ph-fill ph-warning text-caution ml-1"
								title={warnings.join('\n')}
								aria-label="Warnung: {warnings.join(' ')}"
							></i>{/if}
					</span>
					{#if item.locationLabel || item.timeNote || item.teamInfo || item.vehicle}
						<span class="text-base-content/70 flex flex-wrap gap-x-3 text-sm leading-5">
							{#if item.timeNote}<span>{item.timeNote}</span>{/if}
							{#if item.locationLabel}<span>{item.locationLabel}</span>{/if}
							{#if item.vehicle}<span>
									<VehicleIcon vehicle={item.vehicle} class="mr-1" />{vehicleLabel(item.vehicle)}
								</span>{/if}
							{#if item.teamInfo && !item.team}<span>Team-Info</span>{/if}
						</span>
						{#if item.team?.length}<span
								class="text-base-content/70 line-clamp-2 text-sm leading-5"
							>
								Mit {item.team.join(', ')}
							</span>{/if}
					{/if}
					{#if item.responsible?.length}<span class="text-base-content/70 text-sm leading-5">
							<i class="ph-fill ph-crown mr-1" aria-hidden="true"></i>Verantwortlich: {item.responsible.join(
								', '
							)}
						</span>{/if}
				</span>
				{#if people.length}
					{@const c = crew(item)}
					<span
						class="text-base-content/75 col-start-2 flex min-w-0 items-baseline gap-2 pl-4 text-sm leading-6 md:col-start-3 md:pl-0"
					>
						<span class="text-base-content w-6 shrink-0 text-right font-bold tabular-nums">
							{item.personIds.length}
						</span>
						<span class="min-w-0 truncate">
							{#if item.driverIds.length || item.responsibleIds.length}<i
									role="img"
									class="ph-fill {item.driverIds.length ? 'ph-steering-wheel' : 'ph-crown'} mr-1"
									title={item.driverIds.length
										? driversLabel(item.driverIds.length)
										: `${item.responsibleIds.length} verantwortlich`}
									aria-label={item.driverIds.length
										? driversLabel(item.driverIds.length)
										: `${item.responsibleIds.length} verantwortlich`}
								></i><strong class="text-base-content">
									{@render names(c.drivers)}
								</strong>{c.label || c.rest.length ? ', ' : ''}{/if}{c.label ?? ''}{@render names(
								c.rest
							)}
						</span>
					</span>
				{/if}
			</button>
		{/if}
	</li>
{/snippet}

{#if !items.length}
	<p class="text-base-content/70 py-6 text-sm">{emptyMessage}</p>
{:else}
	<ol class="border-base-300/70 flex flex-col border-t">
		{#each untimed as item (item.id)}{@render row(item)}{/each}
		{#each timed as item, i (item.id)}
			{#if i === nowAt}{@render nowLine()}{/if}
			{@render row(item)}
		{/each}
		{#if nowAt === timed.length}{@render nowLine()}{/if}
	</ol>
{/if}
