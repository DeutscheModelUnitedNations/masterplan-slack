<!-- Ein Tag als Kalender: Parallele Punkte stehen nebeneinander. Klick auf freie Zeit legt einen Punkt an (onCreate). -->
<script lang="ts">
	import type { ScheduleItem } from '#lib/types.ts';
	import { plannedEnd } from '#lib/positions.ts';
	import { isShuttle } from '#lib/shuttles.ts';
	import { parseMinutes } from '#lib/utils/dates.ts';
	import { phaseOf, useNow } from '#lib/utils/now.svelte.ts';

	let {
		items,
		date = null,
		warned = new Map(),
		openId = null,
		emptyMessage = 'Noch keine Programmpunkte.',
		onOpen,
		onCreate
	}: {
		items: ScheduleItem[];
		// ISO-Datum des Tages - ist es heute, zeigt der Kalender die aktuelle Uhrzeit an.
		date?: string | null;
		// itemId -> Warnungstexte
		warned?: Map<number, string[]>;
		// gerade im Seitenpanel geöffnet
		openId?: number | null;
		emptyMessage?: string;
		onOpen: (item: ScheduleItem) => void;
		// "HH:MM" der angeklickten freien Stelle
		onCreate?: (time: string) => void;
	} = $props();

	// px pro Stunde: 30 Minuten (Standardlänge ohne Endzeit) = 48px = zwei Textzeilen.
	const HOUR_HEIGHT = 96;
	// Kürzester Kasten (24px). Das Layout rechnet mit dieser sichtbaren Länge, sonst ragt ein
	// 10-Minuten-Punkt in den direkt folgenden hinein; Jetzt/Vergangen nutzen die echte Endzeit.
	const MIN_MINUTES = 15;

	interface LayoutEvent {
		id: number;
		start: number;
		// Sichtbares Ende (mindestens MIN_MINUTES) für Layout und Höhe; für Jetzt/Vergangen zählt phaseOf.
		end: number;
		hasEnd: boolean;
		item: ScheduleItem;
		col: number;
		totalCols: number;
	}

	// Ueberlappende Ereignisse (z.B. parallele Programmpunkte an verschiedenen Orten)
	// nebeneinander in Spalten anordnen - klassischer Cluster+Greedy-Spalten-Ansatz
	// wie bei Tages-Kalenderansichten ueblich.
	function layoutDay(events: Omit<LayoutEvent, 'col' | 'totalCols'>[]): LayoutEvent[] {
		const sorted = [...events].sort((a, b) => a.start - b.start || a.end - b.end);
		const result: LayoutEvent[] = [];
		let cluster: typeof sorted = [];
		let clusterEnd = -Infinity;
		const clusters: (typeof sorted)[] = [];

		for (const e of sorted) {
			if (cluster.length && e.start >= clusterEnd) {
				clusters.push(cluster);
				cluster = [];
				clusterEnd = -Infinity;
			}
			cluster.push(e);
			clusterEnd = Math.max(clusterEnd, e.end);
		}
		if (cluster.length) clusters.push(cluster);

		for (const cl of clusters) {
			const columnEnds: number[] = [];
			const colOf = new Map<number, number>();
			for (const e of cl) {
				let placed = false;
				for (let c = 0; c < columnEnds.length; c++) {
					if (columnEnds[c] <= e.start) {
						columnEnds[c] = e.end;
						colOf.set(e.id, c);
						placed = true;
						break;
					}
				}
				if (!placed) {
					columnEnds.push(e.end);
					colOf.set(e.id, columnEnds.length - 1);
				}
			}
			const totalCols = columnEnds.length;
			for (const e of cl) {
				result.push({ ...e, col: colOf.get(e.id)!, totalCols });
			}
		}
		return result;
	}

	let parsed = $derived(
		items.map((item) => {
			const start = parseMinutes(item.time);
			const end = plannedEnd(item);
			return { item, start, end };
		})
	);
	let withoutTime = $derived(parsed.filter((p) => p.start == null).map((p) => p.item));
	let withTime = $derived(
		parsed.filter(
			(p): p is { item: ScheduleItem; start: number; end: number | null } => p.start != null
		)
	);

	let gridStartHour = $derived.by(() => {
		if (withTime.length === 0) return 8;
		return Math.max(0, Math.floor(Math.min(...withTime.map((t) => t.start)) / 60));
	});
	let gridEndHour = $derived.by(() => {
		if (withTime.length === 0) return 20;
		const maxMin = Math.max(...withTime.map((t) => t.end ?? t.start + 30));
		return Math.min(24, Math.max(gridStartHour + 1, Math.ceil(maxMin / 60)));
	});
	let hours = $derived.by(() => {
		const arr: number[] = [];
		for (let h = gridStartHour; h <= gridEndHour; h++) arr.push(h);
		return arr;
	});

	let laidOut = $derived(
		layoutDay(
			withTime.map((t) => ({
				id: t.item.id,
				start: t.start,
				// Über Mitternacht: der Kasten endet mit dem Raster um 24 Uhr
				end: Math.max(Math.min(t.end ?? t.start + 30, 1440), t.start + MIN_MINUTES),
				hasEnd: t.end != null,
				item: t.item
			}))
		)
	);

	// ---- Jetzt-Markierung ------------------------------------------------
	const now = useNow();
	let isToday = $derived(now.isToday(date));
	let nowMinutes = $derived(now.minutes);
	let nowInGrid = $derived(
		isToday && nowMinutes >= gridStartHour * 60 && nowMinutes <= gridEndHour * 60
	);
	let nowLabel = $derived(now.label);

	function createAt(e: MouseEvent) {
		const minutes = gridStartHour * 60 + (e.offsetY / HOUR_HEIGHT) * 60;
		const snapped = Math.min(1439, Math.floor(minutes / 15) * 15);
		onCreate?.(
			`${String(Math.floor(snapped / 60)).padStart(2, '0')}:${String(snapped % 60).padStart(2, '0')}`
		);
	}

	// Zu viel Text für den Kasten: zuerst fällt die Zeile mit Ort und Personenzahl weg, dann wird
	// die Schrift stufenweise kleiner, bis alles hineinpasst. Ab 10px
	// bleibt es lesbar und wird abgeschnitten (Volltext per Tooltip/Klick). Misst neu, wenn sich die
	// Kastengröße (Fensterbreite, Spalten) oder der Text ändert.
	const FONT_STEPS = [14, 12, 11, 10];
	function fitText(node: HTMLElement, _text: string) {
		const fit = () => {
			const meta = node.querySelector<HTMLElement>('[data-meta]');
			if (meta) {
				meta.hidden = false;
				node.style.fontSize = `${FONT_STEPS[0]}px`;
				if (node.scrollHeight <= node.clientHeight) return;
				meta.hidden = true;
			}
			for (const size of FONT_STEPS) {
				node.style.fontSize = `${size}px`;
				if (node.scrollHeight <= node.clientHeight) break;
			}
		};
		const observer = new ResizeObserver(fit);
		observer.observe(node);
		fit();
		return { update: fit, destroy: () => observer.disconnect() };
	}
</script>

<div class="flex flex-col gap-2">
	{#if items.length === 0}
		<p class="text-base-content/70 py-6 text-sm">{emptyMessage}</p>
	{:else}
		{#if withoutTime.length > 0}
			<div class="flex flex-col gap-1">
				{#each withoutTime as item (item.id)}
					<button
						type="button"
						class="flex items-center gap-2 text-left text-sm border border-base-300 px-2 py-1 hover:bg-base-200"
						onclick={() => onOpen(item)}
					>
						<span class="badge badge-ghost badge-sm shrink-0">{item.timeNote ?? 'ohne Zeit'}</span>
						{#if item.info}<i
								class="fa-solid fa-circle-info shrink-0 opacity-60"
								title="Hinweis"
								aria-label="Hinweis"
							></i>{/if}
						<span class="{item.info ? 'text-base-content/75' : 'font-medium'} truncate">
							{item.title}
						</span>
						{#if item.teamInfo && !item.team}<span class="badge badge-ghost badge-xs shrink-0">
								Team-Info
							</span>{/if}
					</button>
				{/each}
			</div>
		{/if}

		<div class="flex" style="height: {(gridEndHour - gridStartHour) * HOUR_HEIGHT}px">
			<div class="relative w-12 shrink-0">
				{#each hours as h (h)}
					<span
						class="absolute right-2 -translate-y-1/2 text-xs text-base-content/70 tabular-nums
						       {nowInGrid && Math.abs(h * 60 - nowMinutes) < 12 ? 'invisible' : ''}"
						style="top: {(h - gridStartHour) * HOUR_HEIGHT}px"
					>
						{String(h).padStart(2, '0')}:00
					</span>
				{/each}
				{#if nowInGrid}
					<span
						class="absolute right-1 -translate-y-1/2 z-[1] text-xs font-bold tabular-nums text-error-content bg-error px-1"
						style="top: {((nowMinutes - gridStartHour * 60) / 60) * HOUR_HEIGHT}px"
					>
						{nowLabel}
					</span>
				{/if}
			</div>
			<div class="relative flex-1 border-l border-base-300 min-w-0">
				{#each hours as h (h)}
					<div
						class="absolute left-0 right-0 border-t border-base-300/60"
						style="top: {(h - gridStartHour) * HOUR_HEIGHT}px"
					></div>
				{/each}
				{#if onCreate}
					<!-- Nur mit der Maus; mit der Tastatur geht es über „Programmpunkt“ im Seitenkopf. -->
					<button
						type="button"
						tabindex="-1"
						aria-hidden="true"
						class="absolute inset-0 cursor-cell"
						title="Hier einen Programmpunkt anlegen"
						onclick={createAt}
					></button>
				{/if}
				{#each laidOut as ev (ev.id)}
					{@const phase = isToday ? phaseOf(ev.item, nowMinutes) : null}
					<button
						type="button"
						class="absolute border text-left px-1.5 py-0.5 overflow-hidden transition-colors
						       {ev.item.info
							? 'border-dashed border-base-content/30 bg-base-100 hover:bg-base-200'
							: phase === 'current'
								? 'border-error bg-error/15 hover:bg-error/25 z-[1]'
								: 'border-primary/40 bg-primary/10 hover:bg-primary/20'}
						       {ev.id === openId ? 'outline-accent z-[1] outline-3' : ''}
						       {phase === 'past' ? 'opacity-45' : ''}"
						style="top: {((ev.start - gridStartHour * 60) / 60) * HOUR_HEIGHT}px;
						       height: {((ev.end - ev.start) / 60) * HOUR_HEIGHT}px;
						       left: calc({(ev.col / ev.totalCols) * 100}% + 2px);
						       width: calc({100 / ev.totalCols}% - 4px);"
						title="{ev.item.time}{ev.hasEnd ? `–${ev.item.endTime}` : ''} {ev.item.title}"
						onclick={() => onOpen(ev.item)}
						use:fitText={`${ev.item.locationLabel ?? ''}${ev.item.personIds.length}${ev.item.time}${ev.item.endTime ?? ''}${ev.item.title}`}
					>
						<!-- Zeit und Titel in einem Textfluss: kurze Kästen zeigen so wenigstens die erste Zeile ganz,
						     längere umbrechen statt abzuschneiden. Volltext per Tooltip und Klick. -->
						<p class="leading-snug break-words">
							<span class="font-bold tabular-nums">
								{ev.item.time}{#if ev.hasEnd}–{ev.item.endTime}{/if}
							</span>
							{#if ev.item.info}<i
									class="fa-solid fa-circle-info text-[0.85em] opacity-60"
									title="Hinweis"
									aria-label="Hinweis"
								></i>{/if}
							{#if isShuttle(ev.item)}<i
									class="fa-solid fa-van-shuttle text-primary text-[0.85em]"
									aria-label="Shuttle"
								></i>{/if}
							<span class={ev.item.info ? 'text-base-content/75' : 'font-medium'}>
								{ev.item.title}
							</span>
							{#if warned.has(ev.id)}<i
									class="fa-solid fa-triangle-exclamation text-caution text-[0.85em]"
									aria-label="Warnung"
								></i>{/if}
						</p>
						{#if ev.item.locationLabel || ev.item.personIds.length}
							<p data-meta class="text-base-content/75 truncate text-xs leading-snug">
								{#if ev.item.personIds.length}<i class="fa-solid fa-user" aria-hidden="true"></i>
									<span class="sr-only">Personen:</span>{ev.item.personIds.length}{/if}
								{ev.item.locationLabel ?? ''}
							</p>
						{/if}
					</button>
				{/each}
				{#if nowInGrid}
					<div
						class="absolute left-0 right-0 z-[2] pointer-events-none"
						style="top: {((nowMinutes - gridStartHour * 60) / 60) * HOUR_HEIGHT}px"
						aria-label="Aktuelle Uhrzeit {nowLabel}"
					>
						<div class="border-t-2 border-error"></div>
						<span class="absolute -left-1.5 -top-[5px] w-2.5 h-2.5 rounded-full bg-error"></span>
					</div>
				{/if}
			</div>
		</div>
	{/if}
</div>
