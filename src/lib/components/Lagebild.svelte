<!--
	Lagebild: wer gerade wo ist (aus Startorten und Shuttles), Warnungen und die Startorte des Tages.
-->
<script lang="ts">
	import { fetchDays } from '$lib/api/schedule';
	import { client } from '$lib/api/rumbleClient/client';
	import type { ScheduleItem } from '$lib/types';
	import ShuttleCard from './ShuttleCard.svelte';
	import { pickInitialDay } from '$lib/utils/dates';
	import type { Group, Location, Person, ScheduleDay } from '$lib/types';
	import DayTabs from './DayTabs.svelte';
	import DayStarts from './DayStarts.svelte';

	let {
		people,
		locations,
		groups,
		eventId,
		canEdit
	}: { people: Person[]; locations: Location[]; groups: Group[]; eventId: number | null; canEdit: boolean } = $props();

	let days = $state<ScheduleDay[]>([]);
	let dayId = $state<number | null>(null);
	const day = $derived(days.find((d) => d.id === dayId) ?? null);
	let shuttles = $state<ScheduleItem[]>([]);

	async function loadShuttles() {
		if (!dayId) return;
		const rows = (await client.query.shuttles({ __args: { dayId } } as never)) as unknown as ScheduleItem[];
		shuttles = rows.map((i) => ({ ...i, departedAt: i.departedAt && new Date(i.departedAt), arrivedAt: i.arrivedAt && new Date(i.arrivedAt) }));
	}
	$effect(() => {
		dayId;
		shuttles = [];
		loadShuttles();
	});

	$effect(() => {
		if (!eventId) return;
		fetchDays(eventId).then((d) => {
			days = d;
			dayId = pickInitialDay(d)?.id ?? null;
		});
	});
</script>

{#if !eventId}
	<p class="text-base-content/60 text-sm">Erst eine Veranstaltung auswählen.</p>
{:else}
	<DayTabs {days} bind:selectedId={dayId} />
	{#if day}
		<section class="flex flex-col gap-3">
			<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">Shuttles · {day.label}</h2>
			{#each shuttles as item (item.id)}
				<ShuttleCard {item} editor={canEdit} onChange={loadShuttles} />
			{:else}
				<p class="text-base-content/60 text-sm">Keine Shuttles an diesem Tag. Shuttles werden im Ablaufplan angelegt.</p>
			{/each}
		</section>
		{#key day.id}
			<DayStarts {day} {days} {people} {groups} {locations} {canEdit} />
		{/key}
	{:else}
		<p class="text-base-content/60 text-sm">Noch keine Tage angelegt.</p>
	{/if}
{/if}
