<!-- Die Tage einer Veranstaltung zur Auswahl. Viele Tage: seitlich scrollen, der gewählte bleibt im Bild. -->
<script lang="ts">
	import type { ScheduleDay } from '#lib/types.ts';
	import { formatDayShort, todayISO } from '#lib/utils/dates.ts';

	let { days, selectedId = $bindable(null) }: { days: ScheduleDay[]; selectedId: number | null } =
		$props();

	const today = todayISO();
	let strip = $state<HTMLElement>();
	$effect(() => {
		if (!strip || selectedId == null || !days.length) return;
		const tab = strip.querySelector<HTMLElement>('[aria-pressed="true"]');
		if (tab) strip.scrollLeft = tab.offsetLeft - (strip.clientWidth - tab.offsetWidth) / 2;
	});
</script>

{#if days.length > 0}
	<div
		bind:this={strip}
		role="group"
		aria-label="Tag"
		data-tour="tage"
		class="day-strip bg-base-200 flex overflow-x-auto"
	>
		{#each days as day (day.id)}
			{@const isToday = day.date === today}
			{@const on = day.id === selectedId}
			<button
				type="button"
				aria-pressed={on}
				class="relative flex max-w-48 min-w-24 flex-1 cursor-pointer flex-col items-start gap-0.5 px-3 pt-3.5 pb-2 text-left {on
					? 'bg-base-100 ring-base-content/40 font-bold ring-1 ring-inset'
					: 'hover:bg-base-300/60'}"
				onclick={() => (selectedId = day.id)}
			>
				{#if on}<span
						aria-hidden="true"
						class="bg-accent absolute top-1 left-3 h-1.5 w-7 rounded-full"
					></span>{/if}
				<span class="text-sm font-bold whitespace-nowrap tabular-nums">
					{day.date ? formatDayShort(day.date) : 'Ohne Datum'}
					{#if day.planning}<i
							role="img"
							class="ph-duotone ph-eye-slash ml-0.5 text-xs opacity-75"
							title="Planungsmodus: nur fürs Orga-Team sichtbar"
							aria-label="Planungsmodus"
						></i>{/if}
				</span>
				<span class="text-xs leading-tight {on ? 'opacity-90' : 'text-base-content/75'}">
					{#if isToday}<strong class={on ? '' : 'text-danger'}>Heute</strong>{' '}{/if}{day.label}
				</span>
			</button>
		{/each}
	</div>
{/if}
