<!--
	„Lösen“ unter einer Warnung: je beteiligtem Punkt eine Zeile mit dem, was dort hilft. Bei zwei
	Punkten zeigt ein gemeinsamer Zeitstrahl, wo sie sich überschneiden.
-->
<script lang="ts">
	import { DEFAULT_LENGTH } from '#lib/dayGrid.ts';
	import { plannedEnd } from '#lib/positions.ts';
	import { timeLabel, type ScheduleItem } from '#lib/types.ts';
	import { parseMinutes } from '#lib/utils/dates.ts';
	import type { Fix } from '#lib/warningFixes.ts';

	let {
		fixes,
		items,
		link,
		onApply
	}: {
		fixes: Fix[];
		// Die Punkte der Warnung und die, an denen ein Vorschlag etwas ändert
		items: ScheduleItem[];
		// Öffnet den Punkt im Seitenpanel
		link: (item: ScheduleItem) => { href: string; onclick: (e: MouseEvent) => void };
		onApply: (fix: Fix) => Promise<void>;
	} = $props();

	const rows = $derived(
		items.map((item) => {
			const own = fixes.filter((f) => f.itemId === item.id);
			// Gleiche Überschrift („Stattdessen“) = eine Reihe
			const sets = [...new Set(own.map((f) => f.lead))].map((lead) => ({
				lead,
				fixes: own.filter((f) => f.lead === lead)
			}));
			const start = parseMinutes(item.time);
			return {
				item,
				sets,
				start,
				end: start == null ? 0 : (plannedEnd(item) ?? start + DEFAULT_LENGTH)
			};
		})
	);
	// Gemeinsamer Zeitstrahl, nur wenn sich genau zwei Punkte überschneiden
	const clash = $derived.by(() => {
		if (rows.length !== 2 || rows.some((r) => r.start == null)) return null;
		const [a, b] = rows as { start: number; end: number }[];
		const both = [Math.max(a.start, b.start), Math.min(a.end, b.end)];
		if (both[0] >= both[1]) return null;
		const from = Math.min(a.start, b.start);
		const length = Math.max(a.end, b.end) - from;
		return {
			style: (x: number, y: number) =>
				`left: ${((x - from) / length) * 100}%; width: ${((y - x) / length) * 100}%`,
			both
		};
	});
	let busy = $state(false);
	async function apply(fix: Fix) {
		busy = true;
		try {
			await onApply(fix);
		} finally {
			busy = false;
		}
	}
</script>

<div class="bg-base-100 divide-base-300 mt-2 mb-3 divide-y px-4">
	{#each rows as { item, sets, start, end } (item.id)}
		<div
			role="group"
			aria-label={item.title}
			class="grid gap-x-6 gap-y-2 py-3 sm:grid-cols-[minmax(0,14rem)_minmax(0,1fr)]"
		>
			<a {...link(item)} class="group block min-w-0" title="Bearbeiten">
				<span class="block font-semibold group-hover:underline">{item.title}</span>
				<span class="text-base-content/75 block text-xs tabular-nums">{timeLabel(item)}</span>
				{#if clash && start != null}
					<span class="bg-base-200 relative mt-2 block h-1.5" aria-hidden="true">
						<span class="bg-base-content/40 absolute inset-y-0" style={clash.style(start, end)}
						></span>
						<span
							class="bg-warning absolute inset-y-0"
							style={clash.style(clash.both[0], clash.both[1])}
						></span>
					</span>
				{/if}
			</a>
			<div class="flex flex-col gap-2">
				{#each sets as set (set.lead)}
					<div class="flex flex-wrap items-center gap-x-2 gap-y-1.5">
						{#if set.lead}<span class="text-base-content/75 mr-1">{set.lead}</span>{/if}
						{#each set.fixes as fix, n (n)}
							<button class="btn btn-outline btn-xs" disabled={busy} onclick={() => apply(fix)}>
								{#if fix.icon}<i class="ph-duotone {fix.icon}" aria-hidden="true"></i>{/if}
								{fix.label}
								{#if fix.note}<span class="font-normal">{fix.note}</span>{/if}
							</button>
							{#if fix.hint}<span class="text-base-content/75 text-xs">{fix.hint}</span>{/if}
						{/each}
					</div>
				{:else}
					<p class="text-base-content/75">Hier gibt es keinen Vorschlag.</p>
				{/each}
			</div>
		</div>
	{/each}
</div>
