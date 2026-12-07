<!--
	Lagebild: wer gerade wo ist (aus Startorten und Shuttles), Warnungen und die Startorte des Tages.
-->
<script lang="ts">
	import { fetchDays } from '$lib/api/schedule';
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
		{#key day.id}
			<DayStarts {day} {days} {people} {groups} {locations} {canEdit} />
		{/key}
	{:else}
		<p class="text-base-content/60 text-sm">Noch keine Tage angelegt.</p>
	{/if}
{/if}
