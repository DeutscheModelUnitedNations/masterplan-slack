<!--
	Bildfahrplan des Tages, wie bei der Bahn: jeder Ort eine Linie, so dick wie Personen dort sind, jede
	Fahrt eine Schräge zwischen zwei Orten. Zugleich die Zeitleiste für „Wer ist wo“: value = Uhrzeit in
	Minuten (laut Plan), null = abgehakter Stand. Unterorte zählen zu ihrem obersten Ort.
-->
<script lang="ts">
	import { onMount } from 'svelte';
	import { ancestry, type LocationIndex } from '#lib/locations.ts';
	import { plannedEnd, plannedPosition } from '#lib/positions.ts';
	import type { ScheduleItem } from '#lib/types.ts';
	import { parseMinutes, formatMinutes } from '#lib/utils/dates.ts';

	let {
		value = $bindable(null),
		shuttles,
		starts,
		personIds,
		index,
		counts,
		liveIds,
		present,
		changes,
		summary,
		now = null
	}: {
		value?: number | null;
		shuttles: ScheduleItem[];
		starts: Map<number, number | null>;
		// wer gezählt wird (nach Filter)
		personIds: number[];
		index: LocationIndex;
		// oberster Ort -> Personen zur gezeigten Uhrzeit
		counts: Map<number, number>;
		// Orte, an denen gerade wirklich jemand ist (abgehakter Stand)
		liveIds: number[];
		// Ist die Person zu dieser Minute anwesend? changes: Minuten, zu denen jemand kommt oder geht
		present: (personId: number, minutes: number) => boolean;
		changes: number[];
		summary: string;
		// Minuten seit Mitternacht, nur wenn der Tag heute ist
		now?: number | null;
	} = $props();

	const DAY_END = 1439;
	const LANE = 46;
	const THICK = 26;
	const hhmm = formatMinutes;
	const rootOf = (id: number | null) => (id == null ? null : (ancestry(id, index)[0]?.id ?? null));

	const trips = $derived.by(() => {
		const counted = new Set(personIds);
		return shuttles.flatMap((s) => {
			const from = parseMinutes(s.time);
			const a = rootOf(s.fromLocationId);
			const b = rootOf(s.locationId);
			const n = s.personIds.filter((id) => counted.has(id)).length;
			if (from == null || a == null || b == null || !n) return [];
			return [
				{
					from,
					to: plannedEnd(s) ?? from,
					a,
					b,
					n,
					status: s.arrivedAt ? 'done' : s.departedAt ? 'moving' : 'planned'
				}
			];
		});
	});
	// Mehrere Fahrzeuge mit gleicher Zeit und Strecke: ein Band.
	const bands = $derived.by(() => {
		const map = new Map<string, (typeof trips)[number]>();
		for (const t of trips) {
			const key = [t.from, t.to, t.a, t.b, t.status].join();
			const band = map.get(key);
			map.set(key, band ? { ...band, n: band.n + t.n } : t);
		}
		return [...map.values()];
	});
	const COLOR: Record<string, string> = {
		done: 'fill-success stroke-success',
		moving: 'fill-warning stroke-warning',
		planned: 'fill-primary stroke-primary'
	};

	const departures = $derived([...new Set(trips.map((t) => t.from))].sort((a, b) => a - b));
	const marks = $derived([...departures, ...trips.map((t) => t.to), ...(now == null ? [] : [now])]);
	// Volle Stunden um die erste und letzte Fahrt (und jetzt) herum
	const min = $derived(Math.max(0, Math.floor((Math.min(...marks) - 15) / 60) * 60));
	const max = $derived(Math.min(DAY_END, Math.ceil((Math.max(...marks) + 15) / 60) * 60));
	const pos = $derived(value ?? now ?? min);
	const pct = (m: number) => ((Math.min(Math.max(m, min), max) - min) / (max - min)) * 100;
	const prev = $derived(departures.findLast((d) => d < pos));
	const next = $derived(departures.find((d) => d > pos));
	const hours = $derived.by(() => {
		const step = max - min > 600 ? 180 : max - min > 300 ? 120 : 60;
		const out: number[] = [];
		for (let h = Math.ceil(min / step) * step; h <= max; h += step) out.push(h);
		return out;
	});

	// Wie viele wo sind, ändert sich nur an Abfahrten, Ankünften und wenn jemand kommt oder geht.
	const spans = $derived.by(() => {
		const cuts = [...new Set([min, ...trips.flatMap((t) => [t.from, t.to]), ...changes])]
			.filter((m) => m >= min && m < max)
			.sort((a, b) => a - b);
		return cuts.map((from, i) => {
			const at = new Map<number, number>();
			for (const p of personIds) {
				if (!present(p, from)) continue;
				const where = plannedPosition(starts.get(p) ?? null, shuttles, p, from);
				const root = where.kind === 'at' ? rootOf(where.locationId) : null;
				if (root != null) at.set(root, (at.get(root) ?? 0) + 1);
			}
			return { from, to: cuts[i + 1] ?? max, at };
		});
	});
	const most = $derived(Math.max(1, ...spans.flatMap((s) => [...s.at.values()])));
	const thick = (n: number) => Math.max(1.5, (n / most) * THICK);
	// Oben, wo der Tag beginnt, darunter die Ziele in der Reihenfolge, in der sie angefahren werden.
	const lanes = $derived([
		...new Set([
			...[...(spans[0]?.at ?? [])].sort((a, b) => b[1] - a[1]).map(([id]) => id),
			...trips.toSorted((a, b) => a.from - b.from).flatMap((t) => [t.a, t.b]),
			// Abgehakt an einem Ort, den der Plan heute nicht kennt. Heute immer dabei, sonst spränge das Bild beim Ziehen.
			...(now != null || value == null ? liveIds.map(rootOf).filter((id) => id != null) : [])
		])
	]);
	const y = (id: number) => lanes.indexOf(id) * LANE + LANE / 2;
	// Nur heute gibt es ein „Jetzt“; andere Tage beginnen mit dem Plan am Tagesanfang.
	onMount(() => {
		if (now == null && value == null && trips.length) value = min;
	});
	const live = $derived(now == null ? 'Bestätigt' : 'Live');
</script>

{#if !trips.length}
	<p class="text-base-content/70 text-sm">Keine Fahrten mit Uhrzeit an diesem Tag. {summary}</p>
{:else}
	<section class="bg-base-200 flex flex-col gap-3 px-4 py-4" aria-label="Bildfahrplan">
		<div class="flex flex-wrap items-center gap-x-4 gap-y-2">
			<p class="flex flex-wrap items-baseline gap-x-3">
				<strong class="text-2xl font-bold tabular-nums">
					{value == null ? live : hhmm(value)}
				</strong>
				<span class="text-base-content/75 text-sm">
					{value != null
						? 'laut Plan, '
						: now == null
							? 'nur Fahrten, die als losgefahren oder angekommen markiert sind, '
							: ''}{summary}
				</span>
			</p>
			<div class="ml-auto flex items-center gap-1">
				<button
					class="btn btn-ghost btn-sm btn-square"
					disabled={prev == null}
					onclick={() => (value = prev!)}
					aria-label="Vorherige Abfahrt"
					title="Vorherige Abfahrt"
				>
					<i class="ph-fill ph-skip-back" aria-hidden="true"></i>
				</button>
				<button
					class="btn btn-ghost btn-sm btn-square"
					disabled={next == null}
					onclick={() => (value = next!)}
					aria-label="Nächste Abfahrt"
					title="Nächste Abfahrt"
				>
					<i class="ph-fill ph-skip-forward" aria-hidden="true"></i>
				</button>
				{#if value != null}<button class="btn btn-outline btn-sm" onclick={() => (value = null)}>
						{now == null ? 'Nur bestätigte Fahrten zählen' : 'Zurück zu live'}
					</button>
				{:else if now == null}<button class="btn btn-outline btn-sm" onclick={() => (value = min)}>
						Zurück zum Plan
					</button>{/if}
			</div>
		</div>

		<div class="grid grid-cols-[7.5rem_minmax(0,1fr)] gap-x-3 sm:grid-cols-[13rem_minmax(0,1fr)]">
			<ul>
				{#each lanes as id (id)}
					<li
						class="flex items-center justify-between gap-2 text-xs sm:text-sm"
						lang="de"
						style:height="{LANE}px"
					>
						<span class="line-clamp-3 min-w-0 leading-tight font-semibold hyphens-auto break-words">
							{index.get(id)?.name}
						</span>
						<span class="text-lg">{counts.get(id) ?? 0}</span>
					</li>
				{/each}
			</ul>
			<div
				class="has-[:focus-visible]:outline-primary relative outline-offset-4 has-[:focus-visible]:outline-2"
			>
				<svg
					viewBox="0 0 100 {lanes.length * LANE}"
					preserveAspectRatio="none"
					class="block w-full"
					style:height="{lanes.length * LANE}px"
					aria-hidden="true"
				>
					{#each hours as h (h)}<line
							x1={pct(h)}
							x2={pct(h)}
							y1="0"
							y2={lanes.length * LANE}
							class="stroke-base-300"
							vector-effect="non-scaling-stroke"
						/>{/each}
					{#each lanes as id (id)}
						<line
							x1="0"
							x2="100"
							y1={y(id)}
							y2={y(id)}
							class="stroke-base-content/20"
							vector-effect="non-scaling-stroke"
						/>
						{#each spans as s (s.from)}
							{@const n = s.at.get(id) ?? 0}
							{#if n}<rect
									x={pct(s.from)}
									width={pct(s.to) - pct(s.from)}
									y={y(id) - thick(n) / 2}
									height={thick(n)}
									class="fill-primary/35"
								/>{/if}
						{/each}
					{/each}
					{#each bands as t, i (i)}
						{@const h = thick(t.n) / 2}
						{@const x1 = pct(t.from)}
						{@const x2 = pct(t.to)}
						<polygon
							points="{x1},{y(t.a) - h} {x2},{y(t.b) - h} {x2},{y(t.b) + h} {x1},{y(t.a) + h}"
							class={COLOR[t.status]}
							vector-effect="non-scaling-stroke"
						/>
					{/each}
				</svg>
				{#if now != null}<span
						class="bg-error pointer-events-none absolute inset-y-0 w-0.5 -translate-x-1/2"
						style:left="{pct(now)}%"
						aria-hidden="true"
					></span>{/if}
				{#if value != null}
					<span
						class="bg-base-content pointer-events-none absolute -inset-y-1 w-0.5 -translate-x-1/2"
						style:left="{pct(value)}%"
						aria-hidden="true"
					></span>
				{/if}
				<!-- Unsichtbarer Schieberegler über dem ganzen Bild: ziehen, tippen und Pfeiltasten -->
				<input
					type="range"
					class="scrub absolute inset-0 h-full w-full cursor-ew-resize opacity-0"
					{min}
					{max}
					step="1"
					value={pos}
					oninput={(e) => (value = e.currentTarget.valueAsNumber)}
					aria-label="Uhrzeit"
					aria-valuetext="{value == null ? live : `${hhmm(pos)} Uhr laut Plan`}: {lanes
						.map((id) => `${index.get(id)?.name} ${counts.get(id) ?? 0}`)
						.join(', ')}"
				/>
			</div>
			<span></span>
			<div class="text-base-content/70 relative mt-1 h-4 text-xs tabular-nums" aria-hidden="true">
				{#each hours as h, i (h)}<span
						class="absolute {pct(h) < 4
							? ''
							: pct(h) > 96
								? '-translate-x-full'
								: '-translate-x-1/2'} {i % 2 ? 'max-sm:hidden' : ''}"
						style:left="{pct(h)}%"
					>
						{hhmm(h)}
					</span>{/each}
			</div>
		</div>
	</section>
{/if}

<style>
	/* Schmaler Griff, damit die Uhrzeit genau unter dem Finger liegt; senkrecht scrollen geht weiter. */
	.scrub {
		appearance: none;
		touch-action: pan-y;
	}
	.scrub::-webkit-slider-thumb {
		appearance: none;
		width: 1px;
	}
	.scrub::-moz-range-thumb {
		width: 1px;
		border: 0;
	}
</style>
