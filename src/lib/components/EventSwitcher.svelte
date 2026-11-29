<!--
	Auswahl in der Seitenleiste: Marke → Jahrgang → Veranstaltung.
	Fest sichtbar sind der neueste und der vorherige Jahrgang; alle älteren stecken unter „Ältere“,
	damit die Leiste mit jedem Jahr nicht breiter wird. Veranstaltungen ohne Marke oder Jahrgang
	(Altdaten) stehen darunter in einer einfachen Liste.
-->
<script lang="ts">
	import { BRANDS, EVENT_KINDS, type Brand, type Conference } from '$lib/types';

	let {
		conferences,
		selectedId,
		onSelect
	}: { conferences: Conference[]; selectedId: number | null; onSelect: (id: number) => void } = $props();

	// Akzent je Marke in der hellen Designfarb-Stufe – auf dem Navy-Grund gut sichtbar.
	const SWATCH: Record<Brand, string> = { dmun: '#84A4A4', munsh: '#EB1717', munbw: '#F58C1A' };
	const KIND_ORDER = EVENT_KINDS.map((k) => k.id as string);

	const selected = $derived(conferences.find((c) => c.id === selectedId) ?? null);
	const sorted = (list: Conference[]) =>
		[...list].sort((a, b) => KIND_ORDER.indexOf(a.kind ?? 'zz') - KIND_ORDER.indexOf(b.kind ?? 'zz') || a.id - b.id);

	const structured = $derived(conferences.filter((c) => c.brand && c.year));
	const loose = $derived(conferences.filter((c) => !c.brand || !c.year));
	const brands = $derived(BRANDS.filter((b) => structured.some((c) => c.brand === b.id)));
	const activeBrand = $derived(selected?.brand ?? brands[0]?.id ?? null);
	const years = $derived(
		[...new Set(structured.filter((c) => c.brand === activeBrand).map((c) => c.year as number))].sort((a, b) => b - a)
	);
	const activeYear = $derived(selected?.brand === activeBrand ? selected?.year : null);
	const events = $derived(sorted(structured.filter((c) => c.brand === activeBrand && c.year === activeYear)));
	const older = $derived(years.slice(2));

	let olderOpen = $state(false);

	function pickYear(brand: Brand, year: number) {
		olderOpen = false;
		const first = sorted(structured.filter((c) => c.brand === brand && c.year === year))[0];
		if (first) onSelect(first.id);
	}
	function pickBrand(brand: Brand) {
		const latest = Math.max(...structured.filter((c) => c.brand === brand).map((c) => c.year as number));
		pickYear(brand, latest);
	}
	const kindLabel = (c: Conference) => EVENT_KINDS.find((k) => k.id === c.kind)?.label ?? c.name;

	const tile = 'flex min-h-11 cursor-pointer flex-col items-start justify-center gap-1 border px-2.5 py-1.5 text-left text-sm';
	const on = 'bg-base-200 border-base-content/80 font-bold';
	const off = 'border-base-content/20 hover:bg-base-content/5';
</script>

<div class="flex flex-col gap-3 px-5">
	{#if brands.length > 1}
		<div role="group" aria-label="Marke" class="grid grid-cols-3 gap-1.5">
			{#each brands as b (b.id)}
				<button
					type="button"
					class="{tile} {b.id === activeBrand ? on : off}"
					aria-pressed={b.id === activeBrand}
					onclick={() => pickBrand(b.id)}
				>
					<span aria-hidden="true" class="h-2 w-7 rounded-full" style="background: {SWATCH[b.id]}"></span>
					{b.label}
				</button>
			{/each}
		</div>
	{/if}

	{#if activeBrand && years.length > 0}
		<div class="bg-base-200 flex flex-col gap-3 p-3">
			<div role="group" aria-label="Jahrgang" class="grid grid-cols-3 gap-1.5">
				{#each years.slice(0, 2) as y, i (y)}
					<button
						type="button"
						class="{tile} {y === activeYear ? on : off}"
						aria-pressed={y === activeYear}
						onclick={() => pickYear(activeBrand, y)}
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
						<li><button type="button" onclick={() => pickYear(activeBrand, y)}>{y}</button></li>
					{/each}
				</ul>
			{/if}

			{#if events.length > 0}
				<div role="group" aria-label="Veranstaltung" class="flex flex-col gap-1">
					{#each events as c (c.id)}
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

	{#if loose.length > 0}
		<label class="flex flex-col gap-1">
			<span class="px-1 text-xs tracking-widest uppercase opacity-70">
				{structured.length > 0 ? 'Weitere Veranstaltungen' : 'Veranstaltung'}
			</span>
			<select
				class="select select-sm bg-base-200 w-full"
				value={loose.some((c) => c.id === selectedId) ? selectedId : ''}
				onchange={(e) => onSelect(Number(e.currentTarget.value))}
			>
				{#if !loose.some((c) => c.id === selectedId)}
					<option value="" disabled>Auswählen …</option>
				{/if}
				{#each loose as c (c.id)}
					<option value={c.id}>{c.name}</option>
				{/each}
			</select>
		</label>
	{/if}
</div>
