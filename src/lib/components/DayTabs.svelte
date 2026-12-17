<script lang="ts">
	import type { ScheduleDay } from '$lib/types';
	import { formatDayShort, todayISO } from '$lib/utils/dates';

	let { days, selectedId = $bindable(null) }: { days: ScheduleDay[]; selectedId: number | null } = $props();

	const today = todayISO();
</script>

{#if days.length > 0}
	<div role="tablist" class="tabs tabs-box tabs-sm flex-nowrap overflow-x-auto">
		{#each days as day (day.id)}
			{@const isToday = day.date === today}
			<button
				role="tab"
				aria-selected={day.id === selectedId}
				class="tab shrink-0 flex-col h-auto py-1 gap-0 {day.id === selectedId ? 'tab-active' : ''}"
				onclick={() => (selectedId = day.id)}
			>
				<span class="flex items-center gap-1">
					{#if isToday}<span class="w-2 h-2 rounded-full bg-error"></span>{/if}
					{#if day.planning}<i class="fa-solid fa-eye-slash text-[10px] opacity-70" title="Planungsmodus: nur fürs Orga-Team sichtbar" aria-label="Planungsmodus"></i>{/if}
					{day.label}
				</span>
				{#if day.date}
					<span class="text-[10px] {isToday ? 'text-error font-semibold' : 'opacity-60'}">
						{isToday ? 'Heute' : formatDayShort(day.date)}
					</span>
				{/if}
			</button>
		{/each}
	</div>
{/if}
