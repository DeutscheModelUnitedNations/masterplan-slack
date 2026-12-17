<!--
	„Jetzt“ ganz oben in „Mein Plan“, wie der Termin-Kasten im Mitgliedshub: was gerade läuft und was
	als Nächstes kommt – nur am heutigen Tag. Ohne Endzeit gilt ein Punkt bis zum nächsten.
-->
<script lang="ts">
	import type { ScheduleDay, ScheduleItem } from '$lib/types';
	import { plannedEnd } from '$lib/positions';
	import { parseMinutes, toISODate } from '$lib/utils/dates';

	let { days }: { days: { day: ScheduleDay; items: ScheduleItem[] }[] } = $props();

	let now = $state(new Date());
	$effect(() => {
		const timer = setInterval(() => (now = new Date()), 30_000);
		return () => clearInterval(timer);
	});

	const info = $derived.by(() => {
		// Auch der Vortag: was dort über Mitternacht läuft, ist jetzt noch dran.
		const yesterday = new Date(now.getFullYear(), now.getMonth(), now.getDate() - 1);
		const itemsOf = (d: Date, offset: number) =>
			(days.find((x) => x.day.date === toISODate(d))?.items ?? [])
				.filter((item) => !item.info)
				.map((item) => {
					const start = parseMinutes(item.time);
					const end = plannedEnd(item);
					return { item, start: start == null ? null : start + offset, end: end == null ? null : end + offset };
				});
		const nowMin = now.getHours() * 60 + now.getMinutes();
		const timed = [...itemsOf(yesterday, -1440).filter((x) => (x.end ?? 0) > 0), ...itemsOf(now, 0)]
			.filter((x): x is { item: ScheduleItem; start: number; end: number | null } => x.start != null)
			.sort((a, b) => a.start - b.start);
		const withEnd = timed.map((x, i) => ({ ...x, end: x.end ?? timed[i + 1]?.start ?? x.start + 60 }));
		const current = withEnd.find((x) => x.start <= nowMin && nowMin < x.end) ?? null;
		const next = withEnd.find((x) => x.start > nowMin) ?? null;
		if (!current && !next) return null;
		return { current, next, left: current ? current.end - nowMin : 0 };
	});
</script>

{#if info}
	<section
		data-theme="dark"
		aria-label="Gerade dran"
		class="bg-base-100 text-base-content flex flex-wrap items-start gap-6 px-8 py-7"
	>
		<div class="flex min-w-64 flex-1 flex-col items-start gap-3">
			<span aria-hidden="true" class="bg-accent h-2 w-12 rounded-full"></span>
			{#if info.current}
				<span class="text-xs font-bold tracking-widest uppercase opacity-70">
					Jetzt · seit {info.current.item.time} · noch {info.left} Minuten
				</span>
				<span class="text-3xl leading-tight font-light">{info.current.item.title}</span>
				{#if info.current.item.location}
					<span class="flex items-center gap-2 text-sm opacity-85">
						<i class="fa-solid fa-location-dot" aria-hidden="true"></i>{info.current.item.locationLabel ?? info.current.item.location.name}
					</span>
				{/if}
			{:else if info.next}
				<span class="text-xs font-bold tracking-widest uppercase opacity-70">Als Nächstes · {info.next.item.time}</span>
				<span class="text-3xl leading-tight font-light">{info.next.item.title}</span>
				{#if info.next.item.location}
					<span class="flex items-center gap-2 text-sm opacity-85">
						<i class="fa-solid fa-location-dot" aria-hidden="true"></i>{info.next.item.locationLabel ?? info.next.item.location.name}
					</span>
				{/if}
			{/if}
		</div>
		{#if info.current && info.next}
			<div class="flex flex-col gap-1">
				<span class="text-xs tracking-widest uppercase opacity-70">Danach</span>
				<span class="font-bold">{info.next.item.time} {info.next.item.title}</span>
				{#if info.next.item.location}<span class="text-sm opacity-75">{info.next.item.locationLabel ?? info.next.item.location.name}</span>{/if}
			</div>
		{/if}
	</section>
{/if}
