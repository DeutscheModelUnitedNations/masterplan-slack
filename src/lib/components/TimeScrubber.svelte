<!--
	Zeitleiste zum Schieben in „Wer ist wo“: value = Uhrzeit in Minuten (Positionen laut Plan),
	null = live. Die Striche zeigen die Fahrten des Tages, die Pfeile springen zur nächsten Abfahrt.
-->
<script lang="ts">
	let {
		value = $bindable(null),
		trips,
		now = null
	}: {
		value?: number | null;
		trips: { from: number; to: number }[];
		// Minuten seit Mitternacht, nur wenn der Tag heute ist
		now?: number | null;
	} = $props();

	const DAY_END = 1439;
	const hhmm = (m: number) => `${String(Math.floor(m / 60)).padStart(2, '0')}:${String(m % 60).padStart(2, '0')}`;
	const departures = $derived([...new Set(trips.map((t) => t.from))].sort((a, b) => a - b));
	const marks = $derived([...departures, ...trips.map((t) => t.to), ...(now == null ? [] : [now])]);
	// Volle Stunden um die erste und letzte Fahrt (und jetzt) herum
	const min = $derived(Math.max(0, Math.floor((Math.min(...marks) - 15) / 60) * 60));
	const max = $derived(Math.min(DAY_END, Math.ceil((Math.max(...marks) + 15) / 60) * 60));
	const pos = $derived(value ?? now ?? min);
	const pct = (m: number) => ((Math.min(m, max) - min) / (max - min)) * 100;
	const prev = $derived(departures.findLast((d) => d < pos));
	const next = $derived(departures.find((d) => d > pos));
	const hours = $derived.by(() => {
		const step = max - min > 600 ? 180 : max - min > 300 ? 120 : 60;
		const out: number[] = [];
		for (let h = Math.ceil(min / step) * step; h <= max; h += step) out.push(h);
		return out;
	});
</script>

{#if !trips.length}
	<p class="text-base-content/60 text-sm">Keine Zeitleiste: An diesem Tag gibt es keine Fahrten mit Uhrzeit.</p>
{:else}
	<div class="bg-base-200 flex flex-col gap-2 px-4 py-3" role="group" aria-label="Zeitleiste">
		<div class="flex flex-wrap items-center gap-2">
			<span class="text-2xl font-light tabular-nums">{value == null ? 'Live' : hhmm(value)}</span>
			{#if value != null}<span class="text-base-content/60 text-sm">laut Plan</span>{/if}
			<div class="join ml-auto">
				<button class="btn btn-sm join-item" disabled={prev == null} onclick={() => (value = prev!)} aria-label="Vorherige Abfahrt" title="Vorherige Abfahrt">
					<i class="fa-solid fa-backward-step" aria-hidden="true"></i>
				</button>
				<button class="btn btn-sm join-item" disabled={next == null} onclick={() => (value = next!)} aria-label="Nächste Abfahrt" title="Nächste Abfahrt">
					<i class="fa-solid fa-forward-step" aria-hidden="true"></i>
				</button>
			</div>
			<button class="btn btn-sm {value == null ? 'btn-primary' : ''}" aria-pressed={value == null} onclick={() => (value = null)}>Live</button>
		</div>
		<!-- Seitlicher Abstand = halber Griff, damit die Striche unter der Griffmitte liegen -->
		<div class="relative mx-2.5 h-3" aria-hidden="true">
			{#each trips as t, i (i)}
				<span class="bg-primary/50 absolute inset-y-0 min-w-0.5" style:left="{pct(t.from)}%" style:width="{pct(t.to) - pct(t.from)}%"></span>
			{/each}
			{#if now != null}<span class="bg-error absolute -inset-y-0.5 w-0.5" style:left="{pct(now)}%"></span>{/if}
		</div>
		<input
			type="range"
			class="range range-primary range-sm w-full"
			{min}
			{max}
			step="1"
			value={pos}
			oninput={(e) => (value = e.currentTarget.valueAsNumber)}
			aria-label="Uhrzeit"
			aria-valuetext={value == null ? 'Live' : `${hhmm(pos)} Uhr, laut Plan`}
		/>
		<div class="text-base-content/60 relative mx-2.5 h-4 text-xs tabular-nums" aria-hidden="true">
			{#each hours as h (h)}<span class="absolute -translate-x-1/2" style:left="{pct(h)}%">{hhmm(h)}</span>{/each}
		</div>
	</div>
{/if}
