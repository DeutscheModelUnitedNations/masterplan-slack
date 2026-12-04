<!--
	Auswahl in der Seitenleiste: Projekt → Jahrgang → Veranstaltung.
	Fest sichtbar sind der neueste und der vorherige Jahrgang; alle älteren stecken unter „Ältere“,
	damit die Leiste mit jedem Jahr nicht breiter wird.
-->
<script lang="ts">
	import { EVENT_KINDS, PROJECTS, eventLabel, type Event, type Project } from '$lib/types';

	let { events, selectedId, onSelect }: { events: Event[]; selectedId: number | null; onSelect: (id: number) => void } = $props();

	// Akzent je Projekt in der hellen Designfarb-Stufe – auf dem Navy-Grund gut sichtbar.
	const SWATCH: Record<Project, string> = { dmun: '#84A4A4', munsh: '#EB1717', munbw: '#F58C1A' };
	const KIND_ORDER = EVENT_KINDS.map((k) => k.id as string);

	const selected = $derived(events.find((e) => e.id === selectedId) ?? null);
	const sorted = (list: Event[]) => [...list].sort((a, b) => KIND_ORDER.indexOf(a.kind) - KIND_ORDER.indexOf(b.kind) || a.id - b.id);

	const projects = $derived(PROJECTS.filter((p) => events.some((e) => e.project === p.id)));
	const activeProject = $derived(selected?.project ?? projects[0]?.id ?? null);
	const years = $derived([...new Set(events.filter((e) => e.project === activeProject).map((e) => e.year))].sort((a, b) => b - a));
	const activeYear = $derived(selected?.project === activeProject ? selected?.year : null);
	const shown = $derived(sorted(events.filter((e) => e.project === activeProject && e.year === activeYear)));
	const older = $derived(years.slice(2));

	let olderOpen = $state(false);

	function pickYear(project: Project, year: number) {
		olderOpen = false;
		const first = sorted(events.filter((e) => e.project === project && e.year === year))[0];
		if (first) onSelect(first.id);
	}
	function pickProject(project: Project) {
		pickYear(project, Math.max(...events.filter((e) => e.project === project).map((e) => e.year)));
	}
	// Im Jahrgang reicht die Art („VBT“), ein eigener Name geht vor.
	const kindLabel = (e: Event) => e.name?.trim() || EVENT_KINDS.find((k) => k.id === e.kind)?.label || eventLabel(e);

	const tile = 'flex min-h-11 cursor-pointer flex-col items-start justify-center gap-1 border px-2.5 py-1.5 text-left text-sm';
	const on = 'bg-base-200 border-base-content/80 font-bold';
	const off = 'border-base-content/20 hover:bg-base-content/5';
</script>

<div class="flex flex-col gap-3 px-5">
	{#if projects.length > 1}
		<div role="group" aria-label="Projekt" class="grid grid-cols-3 gap-1.5">
			{#each projects as p (p.id)}
				<button
					type="button"
					class="{tile} {p.id === activeProject ? on : off}"
					aria-pressed={p.id === activeProject}
					onclick={() => pickProject(p.id)}
				>
					<span aria-hidden="true" class="h-2 w-7 rounded-full" style="background: {SWATCH[p.id]}"></span>
					{p.label}
				</button>
			{/each}
		</div>
	{/if}

	{#if activeProject && years.length > 0}
		<div class="bg-base-200 flex flex-col gap-3 p-3">
			<div role="group" aria-label="Jahrgang" class="grid grid-cols-3 gap-1.5">
				{#each years.slice(0, 2) as y, i (y)}
					<button
						type="button"
						class="{tile} {y === activeYear ? on : off}"
						aria-pressed={y === activeYear}
						onclick={() => pickYear(activeProject, y)}
					>
						{y}
						<span class="text-xs font-normal opacity-70">{i === 0 ? 'aktuell' : 'Archiv'}</span>
					</button>
				{/each}
				{#if older.length > 0}
					{@const olderActive = activeYear != null && older.includes(activeYear)}
					<button
						type="button"
						class="{tile} {olderActive ? on : off}"
						aria-expanded={olderOpen}
						onclick={() => (olderOpen = !olderOpen)}
					>
						{olderActive ? activeYear : 'Ältere'}
						<span class="text-xs font-normal opacity-70">{olderActive ? 'Archiv' : `${older.length} Jahre`}</span>
					</button>
				{/if}
			</div>

			{#if olderOpen}
				<ul class="menu bg-base-100 w-full p-1" aria-label="Ältere Jahrgänge">
					{#each older as y (y)}
						<li><button type="button" onclick={() => pickYear(activeProject, y)}>{y}</button></li>
					{/each}
				</ul>
			{/if}

			{#if shown.length > 0}
				<div role="group" aria-label="Veranstaltung" class="flex flex-col gap-1">
					{#each shown as c (c.id)}
						<button
							type="button"
							class="{tile} !flex-row !items-center !justify-between {c.id === selectedId ? on : 'border-transparent hover:bg-base-content/5'}"
							aria-pressed={c.id === selectedId}
							onclick={() => onSelect(c.id)}
						>
							{kindLabel(c)}
						</button>
					{/each}
				</div>
			{/if}
		</div>
	{/if}

</div>
