<!--
	Ein Tag als Liste: Uhrzeit, Punkt mit Ort, wer dabei ist. Heute mit Jetzt-Linie, Vergangenes tritt zurück.
	Genutzt im Ablaufplan (mit Personen und Warnungen) und in „Mein Plan“ (ohne; Fahrten als Karte über `shuttle`).
-->
<script lang="ts">
	import type { Snippet } from 'svelte';
	import { isShuttle } from '$lib/shuttles';
	import type { Group, Person, ScheduleItem } from '$lib/types';
	import { parseMinutes } from '$lib/utils/dates';
	import { phaseOf, useNow } from '$lib/utils/now.svelte';

	let {
		items,
		date = null,
		people = [],
		groups = [],
		warned = new Map(),
		openId = null,
		emptyMessage,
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
		emptyMessage: string;
		onOpen: (item: ScheduleItem) => void;
		shuttle?: Snippet<[ScheduleItem]>;
	} = $props();

	const now = useNow();
	const today = $derived(now.isToday(date));
	const untimed = $derived(items.filter((i) => parseMinutes(i.time) == null));
	const timed = $derived(
		items.filter((i) => parseMinutes(i.time) != null).sort((a, b) => parseMinutes(a.time)! - parseMinutes(b.time)! || a.sortOrder - b.sortOrder || a.id - b.id)
	);
	// Die Jetzt-Linie steht vor dem ersten Punkt, der später beginnt.
	const nowAt = $derived.by(() => {
		if (!today) return -1;
		const i = timed.findIndex((x) => parseMinutes(x.time)! > now.minutes);
		return i < 0 ? timed.length : i;
	});

	const nameOf = $derived(new Map(people.map((p) => [p.id, p.name])));
	const groupByMembers = $derived(new Map(groups.filter((g) => g.personIds.length).map((g) => [[...g.personIds].sort((a, b) => a - b).join(), g.name])));
	// Genau eine Gruppe -> ihr Name, sonst die Personen selbst. Wer fährt, steht fett davor.
	function who(item: ScheduleItem): string {
		if (!item.personIds.length) return 'Niemand eingeteilt';
		if (item.personIds.length === people.length) return 'Alle';
		const group = groupByMembers.get([...item.personIds].sort((a, b) => a - b).join());
		if (group) return group;
		return names(item.personIds.filter((id) => !item.driverIds.includes(id)));
	}
	const names = (ids: number[]) =>
		ids
			.map((id) => nameOf.get(id) ?? '?')
			.sort((a, b) => a.localeCompare(b, 'de'))
			.join(', ');
</script>

{#snippet nowLine()}
	<li id="jetzt" class="flex scroll-mt-40 items-center gap-3 py-0.5" aria-label="Jetzt, {now.label}">
		<span class="text-danger w-14 shrink-0 text-right text-sm font-bold tabular-nums">{now.label}</span>
		<span class="bg-error h-0.5 w-full rounded-full" aria-hidden="true"></span>
	</li>
{/snippet}

{#snippet row(item: ScheduleItem)}
	{@const phase = today ? phaseOf(item, now.minutes) : null}
	{@const open = item.id === openId}
	{@const warnings = warned.get(item.id)}
	<li class="border-base-300/70 border-b">
		{#if shuttle && isShuttle(item)}
			<div class="py-3 {phase === 'past' && item.arrivedAt ? 'opacity-60' : ''}">{@render shuttle(item)}</div>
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
						<span class="block leading-6 font-bold {phase === 'past' ? 'text-base-content/60' : ''}">{item.time}</span>
						{#if item.endTime}<span class="text-base-content/65 block text-xs">bis {item.endTime}</span>{/if}
					{:else}
						<span class="text-base-content/65 block text-xs leading-6">ohne Zeit</span>
					{/if}
				</span>
				<span class="relative flex min-w-0 flex-col pl-4 {phase === 'past' ? 'text-base-content/60' : ''}">
					<!-- Die Pille: geöffnet = Akzentfarbe, sonst Art des Punkts -->
					<span
						aria-hidden="true"
						class="absolute inset-y-0.5 left-0 w-1.5 rounded-full {open
							? 'bg-accent'
							: item.info
								? 'border-base-content/35 border border-dashed'
								: isShuttle(item)
									? 'bg-primary'
									: 'bg-primary/30'}"
					></span>
					<span class="leading-6 break-words">
						{#if isShuttle(item)}<i class="fa-solid fa-van-shuttle text-primary mr-1" title="Shuttle" aria-label="Shuttle"></i>{/if}
						{#if item.info}<span class="badge badge-ghost badge-sm mr-1">Hinweis</span>{/if}
						<span class={item.info ? '' : 'font-medium'}>{item.title}</span>
						{#if warnings}<i class="fa-solid fa-triangle-exclamation text-caution ml-1" title={warnings.join('\n')} aria-label="Warnung: {warnings.join(' ')}"></i>{/if}
					</span>
					{#if item.locationLabel || item.timeNote || item.teamInfo}
						<span class="text-base-content/70 flex flex-wrap gap-x-3 text-sm leading-5">
							{#if item.timeNote}<span>{item.timeNote}</span>{/if}
							{#if item.locationLabel}<span>{item.locationLabel}</span>{/if}
							{#if item.teamInfo && !item.team}<span>Team-Info</span>{/if}
						</span>
						{#if item.team?.length}<span class="text-base-content/70 line-clamp-2 text-sm leading-5">Mit {item.team.join(', ')}</span>{/if}
					{/if}
				</span>
				{#if people.length}
					<span class="text-base-content/75 col-start-2 flex min-w-0 items-baseline gap-2 pl-4 text-sm leading-6 md:col-start-3 md:pl-0">
						<span class="text-base-content w-6 shrink-0 text-right font-bold tabular-nums">{item.personIds.length}</span>
						<span class="min-w-0 truncate">
							{#if item.driverIds.length}<i class="fa-solid fa-steering-wheel mr-1" title="{item.driverIds.length} am Steuer" aria-label="{item.driverIds.length} am Steuer"></i><strong class="text-base-content">{names(item.driverIds)}</strong>{who(item) && ', '}{/if}{who(item)}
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
