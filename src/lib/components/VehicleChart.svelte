<!--
	Wo welches Fahrzeug an einem Tag steht und fährt, wie im Bildfahrplan (DayChart): jeder oberste Ort eine
	Zeile, jedes Fahrzeug eine Linie. Gestrichelt = Leerfahrt fehlt. Alle Angaben stehen auch als Liste
	darunter (VehiclesEditor), das Bild ist für Screenreader deshalb ausgeblendet.
-->
<script lang="ts">
	import { vehicleDay } from '#lib/dayRoutes.ts';
	import { ancestry, type LocationIndex } from '#lib/locations.ts';
	import type { VehicleTrip } from '#lib/shuttles.ts';
	import type { Vehicle } from '#lib/types.ts';
	import { formatMinutes } from '#lib/utils/dates.ts';
	import VehicleIcon from './VehicleIcon.svelte';

	let {
		vehicles,
		shown,
		trips,
		date,
		index,
		range,
		now = null
	}: {
		// alle, damit die Farbe eines Fahrzeugs beim Filtern gleich bleibt
		vehicles: Vehicle[];
		shown: Set<number>;
		// der ganzen Veranstaltung: am Vortag endet, wo ein Fahrzeug morgens steht
		trips: VehicleTrip[];
		date: string;
		index: LocationIndex;
		// Minuten, wie die Zeitleisten darunter
		range: [number, number];
		now?: number | null;
	} = $props();

	const GAP = 9;
	const rootOf = (id: number | null) => (id == null ? null : (ancestry(id, index)[0]?.id ?? null));
	const lines = $derived(
		vehicles
			.map((v, n) => ({
				v,
				color: `var(--cal-${n < 7 ? n + 1 : 0})`,
				day: vehicleDay(trips, v.id, date)
			}))
			.filter((l) => shown.has(l.v.id) && l.day.stands.some((s) => s.at != null))
	);
	const lanes = $derived([
		...new Set(
			lines
				.flatMap((l) => [
					...l.day.stands.map((s) => ({ at: s.from, loc: rootOf(s.at) })),
					...l.day.drives.flatMap((d) => [
						{ at: d.from, loc: rootOf(d.trip.fromLocationId) },
						{ at: d.to, loc: rootOf(d.trip.locationId) }
					])
				])
				.sort((a, b) => a.at - b.at)
				.flatMap((x) => x.loc ?? [])
		)
	]);
	const lane = $derived(Math.max(44, lines.length * GAP + 22));
	const x = (m: number) =>
		((Math.min(Math.max(m, range[0]), range[1]) - range[0]) / (range[1] - range[0])) * 100;
	// Jedes Fahrzeug hat in jeder Zeile dieselbe Spur
	const y = (loc: number | null, n: number) =>
		lanes.indexOf(rootOf(loc)!) * lane + lane / 2 + (n - (lines.length - 1) / 2) * GAP;
	const hours = $derived.by(() => {
		const step = range[1] - range[0] > 600 ? 180 : 120;
		const out: number[] = [];
		for (let h = Math.ceil(range[0] / step) * step; h <= range[1]; h += step) out.push(h);
		return out;
	});
	const name = (id: number | null) => (id == null ? '?' : (index.get(id)?.name ?? '?'));
	let active = $state<number | null>(null);
</script>

{#if lines.length}
	<figure class="bg-base-200 flex flex-col gap-3 px-4 py-4">
		<figcaption class="flex flex-wrap items-center gap-x-4 gap-y-1 text-sm">
			<span class="sr-only">Standorte der Fahrzeuge im Tagesverlauf:</span>
			{#each lines as l (l.v.id)}
				<!-- svelte-ignore a11y_no_static_element_interactions -->
				<span
					class="flex items-center gap-1.5"
					onpointerenter={() => (active = l.v.id)}
					onpointerleave={() => (active = null)}
				>
					<span class="h-1 w-5" style:background={l.color} aria-hidden="true"></span>
					<VehicleIcon vehicle={l.v} />
					{l.v.name}
				</span>
			{/each}
			{#if lines.some((l) => l.day.jumps.length)}<span class="text-base-content/75">
					Gestrichelt: Leerfahrt fehlt
				</span>{/if}
		</figcaption>
		<div
			class="grid grid-cols-[7.5rem_minmax(0,1fr)] gap-x-3 sm:grid-cols-[13rem_minmax(0,1fr)]"
			aria-hidden="true"
		>
			<ul>
				{#each lanes as id (id)}
					<li class="flex items-center text-xs sm:text-sm" lang="de" style:height="{lane}px">
						<span class="line-clamp-3 min-w-0 leading-tight font-semibold hyphens-auto break-words">
							{name(id)}
						</span>
					</li>
				{/each}
			</ul>
			<div class="relative">
				<svg
					viewBox="0 0 100 {lanes.length * lane}"
					preserveAspectRatio="none"
					class="block w-full"
					style:height="{lanes.length * lane}px"
				>
					{#each lanes as id, i (id)}{#if i}<line
								x1="0"
								x2="100"
								y1={i * lane}
								y2={i * lane}
								class="stroke-base-300"
								vector-effect="non-scaling-stroke"
							/>{/if}{/each}
					{#each hours as h (h)}<line
							x1={x(h)}
							x2={x(h)}
							y1="0"
							y2={lanes.length * lane}
							class="stroke-base-300"
							vector-effect="non-scaling-stroke"
						/>{/each}
					{#each lines as l, n (l.v.id)}
						{@const stands = l.day.stands.filter((s) => s.at != null)}
						{@const drives = l.day.drives.filter(
							(d) => d.trip.fromLocationId != null && d.trip.locationId != null
						)}
						<g
							stroke={l.color}
							opacity={active == null || active === l.v.id ? 1 : 0.25}
							onpointerenter={() => (active = l.v.id)}
							onpointerleave={() => (active = null)}
							role="presentation"
						>
							{#each stands as s (s.from)}
								{@const d = `M${x(s.from)},${y(s.at, n)}H${x(s.to)}`}
								<path {d} stroke-width="2" vector-effect="non-scaling-stroke" />
								<!-- breite unsichtbare Fläche zum Treffen -->
								<path {d} stroke="transparent" stroke-width="9" vector-effect="non-scaling-stroke">
									<title>
										{l.v.name}: steht in {name(s.at)}, {formatMinutes(s.from)}–{s.to === 1440
											? '24:00'
											: formatMinutes(s.to)}
									</title>
								</path>
							{/each}
							{#each l.day.jumps as j (j.minutes)}
								<path
									d="M{x(j.minutes)},{y(j.from, n)}V{y(j.to, n)}"
									stroke-width="2"
									stroke-dasharray="4 4"
									vector-effect="non-scaling-stroke"
								>
									<title>{l.v.name}: Leerfahrt fehlt von {name(j.from)} nach {name(j.to)}</title>
								</path>
							{/each}
							{#each drives as t (t.trip.id)}
								{@const d = `M${x(t.from)},${y(t.trip.fromLocationId, n)}L${x(t.to)},${y(t.trip.locationId, n)}`}
								<path {d} stroke-width="5" vector-effect="non-scaling-stroke" />
								<path {d} stroke="transparent" stroke-width="14" vector-effect="non-scaling-stroke">
									<title>
										{l.v.name}: {formatMinutes(t.from)}{t.to > t.from
											? `–${formatMinutes(t.to)}`
											: ''}
										{name(t.trip.fromLocationId)} nach {name(t.trip.locationId)}
									</title>
								</path>
							{/each}
						</g>
					{/each}
				</svg>
				{#if now != null && now >= range[0] && now <= range[1]}<span
						class="bg-error pointer-events-none absolute inset-y-0 w-0.5 -translate-x-1/2"
						style:left="{x(now)}%"
					></span>{/if}
			</div>
			<span></span>
			<div class="text-base-content/70 relative mt-1 h-4 text-xs tabular-nums">
				{#each hours as h, i (h)}<span
						class="absolute {x(h) < 4
							? ''
							: x(h) > 96
								? '-translate-x-full'
								: '-translate-x-1/2'} {i % 2 ? 'max-sm:hidden' : ''}"
						style:left="{x(h)}%"
					>
						{formatMinutes(h % 1440)}
					</span>{/each}
			</div>
		</div>
	</figure>
{/if}
