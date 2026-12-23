<!-- Warnungen nach Art, wichtige zuerst (warningSections); die Zeile selbst (ein <li>) liefert die Ansicht. -->
<script lang="ts">
	import type { Snippet } from 'svelte';
	import type { WarningRow, WarningSection } from '#lib/positions.ts';

	let { sections, row }: { sections: WarningSection[]; row: Snippet<[WarningRow]> } = $props();

	const levels = $derived(
		[
			{ title: 'Wichtig', list: sections.filter((s) => s.urgent) },
			{ title: 'Bitte prüfen', list: sections.filter((s) => !s.urgent) }
		].filter((l) => l.list.length)
	);
	// Wenige Warnungen stehen ganz da; bei vielen nur die kurzen wichtigen Listen, der Rest klappt auf
	const FEW = 5;
	const total = $derived(sections.reduce((n, s) => n + s.rows.length, 0));
</script>

{#each levels as level (level.title)}
	<div class="flex flex-col">
		<h3 class="text-sm font-bold">{level.title}</h3>
		{#each level.list as s (s.title)}
			<details class="group/art text-sm" open={total <= FEW || (s.urgent && s.rows.length <= FEW)}>
				<summary
					class="flex min-h-9 cursor-pointer list-none items-center gap-2 [&::-webkit-details-marker]:hidden"
				>
					<i
						class="ph-bold ph-caret-right w-3 text-[0.6rem] transition-transform group-open/art:rotate-90 motion-reduce:transition-none"
						aria-hidden="true"
					></i>
					<span>{s.title}</span>
					<strong class="tabular-nums">{s.rows.length}</strong>
				</summary>
				<ul class="mb-2 pl-5">
					{#each s.rows as w (w.keys[0])}{@render row(w)}{/each}
				</ul>
			</details>
		{/each}
	</div>
{/each}
