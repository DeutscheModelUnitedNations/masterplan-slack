<!--
	Wer wann da ist: je Person und Tag eine Zeitleiste von 0 bis 24 Uhr, darüber je Tag die Zahl der
	Anwesenden pro Stunde. Ohne Eintrag gilt eine Person als da (hell dargestellt).
-->
<script lang="ts">
	import { daySegments, presencesLabel } from '#lib/presence.ts';
	import type { Person, ScheduleDay } from '#lib/types.ts';
	import { formatDayShort, formatMinutes } from '#lib/utils/dates.ts';

	let {
		people,
		days,
		onOpen
	}: { people: Person[]; days: ScheduleDay[]; onOpen?: (p: Person) => void } = $props();

	const dated = $derived(days.filter((d): d is ScheduleDay & { date: string } => d.date != null));
	const pct = (m: number) => `${(m / 1440) * 100}%`;
	const hhmm = (m: number) => (m === 1440 ? '24:00' : formatMinutes(m));
	// Person -> Tag -> Abschnitte
	const segments = $derived(
		new Map(people.map((p) => [p.id, dated.map((d) => daySegments(p.presences, d.date))]))
	);
	// Je Tag und Stunde: wer mindestens einen Teil der Stunde da ist
	const hours = $derived(
		dated.map((_, i) =>
			Array.from(
				{ length: 24 },
				(_, h) =>
					people.filter((p) =>
						segments.get(p.id)![i].some(([a, b]) => a < h * 60 + 60 && b > h * 60)
					).length
			)
		)
	);
	const most = $derived(Math.max(1, ...hours.flat()));
	const cols = $derived(
		`grid-template-columns: min(13rem, 35vw) repeat(${dated.length}, minmax(7.5rem, 1fr))`
	);
</script>

{#if !dated.length}
	<p class="bg-base-200 p-6">
		Noch keine Tage mit Datum. Ohne Datum lässt sich die Anwesenheit nicht zuordnen.
	</p>
{:else}
	<p class="text-base-content/75 max-w-prose text-sm">
		Jeder Balken ist ein Tag von 0 bis 24 Uhr. Hell heißt: nichts eingetragen, gilt als da. Oben die
		Zahl der Anwesenden pro Stunde.
	</p>
	<!-- relative: sonst hängen die sr-only-Texte (absolut) am Seitenrand und verbreitern die Seite -->
	<div class="relative overflow-x-auto pb-2">
		<div
			class="grid min-w-max gap-x-3"
			style={cols}
			role="table"
			aria-label="Anwesenheit nach Tagen"
		>
			<div role="row" class="contents">
				<span role="columnheader" class="bg-base-100 sticky left-0 z-10"></span>
				{#each dated as d, i (d.id)}
					{@const peak = Math.max(...hours[i])}
					<div role="columnheader" class="flex flex-col gap-1 pb-2">
						<span class="text-sm leading-5">
							<strong>{formatDayShort(d.date)}</strong>
							<span class="text-base-content/70">bis zu {peak}</span>
						</span>
						<div class="bg-base-200 flex h-10 items-end gap-px px-px" aria-hidden="true">
							{#each hours[i] as n, h (h)}
								<span
									class="bg-base-content/50 flex-1"
									style:height="{(n / most) * 100}%"
									title="{h}–{h + 1} Uhr: {n} da"
								></span>
							{/each}
						</div>
						<span
							class="text-base-content/60 flex justify-between text-[0.65rem] tabular-nums"
							aria-hidden="true"
						>
							<span>0</span><span>6</span><span>12</span><span>18</span><span>24</span>
						</span>
					</div>
				{/each}
			</div>
			{#each people as p (p.id)}
				{@const unset = !p.presences.length}
				<div role="row" class="contents">
					<span
						role="rowheader"
						class="bg-base-100 border-base-300/70 sticky left-0 z-10 flex items-center border-t py-1 text-sm"
					>
						{#if onOpen}
							<button
								class="hover:bg-base-200 w-full cursor-pointer truncate px-1 text-left"
								onclick={() => onOpen(p)}
								title={unset ? p.name : `${p.name}: ${presencesLabel(p.presences)}`}
							>
								{p.name}
							</button>
						{:else}
							<span class="truncate px-1" title={p.name}>{p.name}</span>
						{/if}
					</span>
					{#each dated as d, i (d.id)}
						{@const segs = segments.get(p.id)![i]}
						{@const text = unset
							? 'nichts eingetragen, gilt als da'
							: segs.length
								? segs.map(([a, b]) => `${hhmm(a)}–${hhmm(b)}`).join(', ')
								: 'nicht da'}
						<div
							role="cell"
							class="border-base-300/70 flex items-center border-t"
							title="{formatDayShort(d.date)} {text}"
						>
							<span class="sr-only">{formatDayShort(d.date)}: {text}</span>
							<span
								class="bg-base-300/50 relative block h-3 w-full overflow-hidden rounded-full"
								aria-hidden="true"
							>
								{#each segs as [a, b] (a)}
									<span
										class="absolute inset-y-0 rounded-full {unset
											? 'bg-base-content/20'
											: 'bg-base-content/50'}"
										style:left={pct(a)}
										style:width={pct(b - a)}
									></span>
								{/each}
							</span>
						</div>
					{/each}
				</div>
			{/each}
		</div>
	</div>
{/if}
