<!--
	Ein Tag als Kalender: Parallele Punkte stehen nebeneinander. Klick auf freie Zeit legt einen Punkt an
	(onCreate). Mit der Maus lassen sich Punkte verschieben und am Rand verlängern (onMove), nicht mit dem
	Finger: dort soll Scrollen nichts verschieben. Nach kurzem Hover (oder mit Tastaturfokus) steht alles
	zum Punkt in einer Karte. Strg + Mausrad ändert die Stundenhöhe.
-->
<script lang="ts" module>
	// px pro Stunde, für alle Kalender auf der Seite gleich und im Browser gemerkt
	const ZOOMS = [48, 64, 96, 144, 216];
	const zoom = $state({ height: 96 });
	export const calendarZoom = {
		get height() {
			return zoom.height;
		},
		// 1 = nächste Stufe größer, -1 = kleiner
		step(by: 1 | -1) {
			zoom.height = ZOOMS[ZOOMS.indexOf(zoom.height) + by] ?? zoom.height;
			localStorage.setItem('kalender-zoom', String(zoom.height));
		},
		can: (by: 1 | -1) => ZOOMS[ZOOMS.indexOf(zoom.height) + by] != null
	};
</script>

<script lang="ts">
	import { onMount, tick } from 'svelte';
	import { cubicOut } from 'svelte/easing';
	import { prefersReducedMotion } from 'svelte/motion';
	import { fade, fly } from 'svelte/transition';
	import VehicleIcon from './VehicleIcon.svelte';
	import { vehicleLabel, type Person, type ScheduleItem } from '#lib/types.ts';
	import {
		colorizer,
		dragSpan,
		drawSpan,
		hourRange,
		strength,
		DEFAULT_LENGTH,
		type DragMode,
		type Hue
	} from '#lib/dayGrid.ts';
	import { formatEnd, formatMinutes, parseMinutes } from '#lib/utils/dates.ts';
	import { plannedEnd } from '#lib/positions.ts';
	import { isShuttle } from '#lib/shuttles.ts';
	import { phaseOf, useNow } from '#lib/utils/now.svelte.ts';

	let {
		items,
		date = null,
		warned = new Map(),
		openId = null,
		emptyMessage = 'Noch keine Programmpunkte.',
		onOpen,
		onCreate,
		onMove,
		people = [],
		colorsOf = colorizer('art', [], new Map(), []),
		range,
		free = []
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
		// "HH:MM" der angeklickten freien Stelle, beim Aufziehen auch das Ende
		onCreate?: (time: string, endTime?: string) => void;
		// Neue Zeiten nach dem Ziehen; der Kasten bleibt an der neuen Stelle, bis gespeichert ist
		onMove?: (item: ScheduleItem, time: string, endTime: string | null) => Promise<void>;
		// für die Namen in der Karte
		people?: Person[];
		colorsOf?: (item: ScheduleItem) => Hue[];
		// Stunden von/bis; damit steht das Raster auch ohne Punkte da
		range?: [number, number];
		// hervorgehobene freie Zeiten in Minuten
		free?: [number, number][];
	} = $props();

	const HOUR_HEIGHT = $derived(calendarZoom.height);
	// Kürzester Kasten (24px). Das Layout rechnet mit dieser sichtbaren Länge, sonst ragt ein
	// 10-Minuten-Punkt in den direkt folgenden hinein; Jetzt/Vergangen nutzen die echte Endzeit.
	const minMinutes = $derived((24 / HOUR_HEIGHT) * 60);
	onMount(() => {
		const saved = Number(localStorage.getItem('kalender-zoom'));
		if (ZOOMS.includes(saved)) zoom.height = saved;
	});
	// Die Uhrzeit unter dem Mauszeiger bleibt beim Zoomen stehen.
	function wheelZoom(node: HTMLElement) {
		const onwheel = async (e: WheelEvent) => {
			if (!e.ctrlKey) return;
			e.preventDefault();
			const top = node.getBoundingClientRect().top;
			const share = (e.clientY - top) / node.offsetHeight;
			calendarZoom.step(e.deltaY < 0 ? 1 : -1);
			await tick();
			scrollBy(0, node.getBoundingClientRect().top + share * node.offsetHeight - e.clientY);
		};
		node.addEventListener('wheel', onwheel, { passive: false });
		return { destroy: () => node.removeEventListener('wheel', onwheel) };
	}

	// ---- Ziehen -----------------------------------------------------------------
	let drag = $state.raw<{
		item: ScheduleItem;
		mode: DragMode;
		fromY: number;
		was: { start: number; end: number | null };
		now: { start: number; end: number | null };
		moved: boolean;
		saving: boolean;
	} | null>(null);
	// Nach dem Loslassen kommt noch ein Klick, der den Punkt nicht öffnen soll
	let swallowClick = false;
	// Abgefahrene Fahrten sind gesperrt
	const movable = (i: ScheduleItem) => onMove != null && !i.departedAt;
	function grab(e: PointerEvent, item: ScheduleItem) {
		swallowClick = false;
		hideCard();
		if (e.button !== 0 || e.pointerType === 'touch' || !movable(item) || drag) return;
		const was = { start: parseMinutes(item.time)!, end: plannedEnd(item) };
		const box = e.currentTarget as HTMLElement;
		// Die Rahmenlinie gehört zum Rand, auch wenn der Griff darin erst darunter beginnt
		const line = e.offsetY < 0 ? 'start' : e.offsetY >= box.clientHeight ? 'end' : null;
		const edge =
			e.target === box && line
				? box.querySelector<HTMLElement>(`[data-edge=${line}]`)
				: (e.target as HTMLElement);
		const mode = (edge?.dataset.edge ?? 'move') as DragMode;
		drag = { item, mode, fromY: e.pageY, was, now: was, moved: false, saving: false };
		box.setPointerCapture(e.pointerId);
	}
	function pull(e: PointerEvent) {
		if (!drag || drag.saving) return;
		const by = e.pageY - drag.fromY;
		// Ein paar Pixel Zittern sind noch ein Klick
		if (!drag.moved && Math.abs(by) < 5) return;
		swallowClick = true;
		drag = { ...drag, moved: true, now: dragSpan(drag.was, drag.mode, (by / HOUR_HEIGHT) * 60) };
	}
	async function drop() {
		if (!drag || drag.saving) return;
		const { item, was, now, moved } = drag;
		if (!moved || (was.start === now.start && was.end === now.end)) return void (drag = null);
		drag = { ...drag, saving: true };
		try {
			await onMove!(
				item,
				formatMinutes(now.start),
				now.end == null ? null : formatMinutes(now.end)
			);
		} finally {
			drag = null;
		}
	}

	// ---- Karte mit allen Angaben ------------------------------------------------
	const cardId = $props.id();
	const HOVER_MS = 400;
	const motion = (ms: number) => (prefersReducedMotion.current ? 0 : ms);
	let card = $state.raw<{ item: ScheduleItem; style: string; from: number } | null>(null);
	let cardTimer: ReturnType<typeof setTimeout> | undefined;
	function hideCard() {
		clearTimeout(cardTimer);
		card = null;
	}
	function showCard(node: HTMLElement, item: ScheduleItem, after: number) {
		clearTimeout(cardTimer);
		cardTimer = setTimeout(() => {
			const box = node.getBoundingClientRect();
			const WIDTH = 288;
			const right = box.right + 8 + WIDTH < innerWidth;
			// Neben dem Kasten, sonst über seinem rechten Teil; nie aus dem Fenster heraus
			const left = right ? box.right + 8 : Math.max(8, box.right - WIDTH - 8);
			const y = Math.max(8, box.top);
			card = {
				item,
				// Gleitet von der Seite des Kastens her
				from: right ? -10 : 10,
				style:
					y < innerHeight / 2
						? `left: ${left}px; top: ${y}px; max-height: ${innerHeight - y - 8}px`
						: `left: ${left}px; bottom: ${Math.max(8, innerHeight - box.bottom)}px`
			};
		}, after);
	}
	onMount(() => () => clearTimeout(cardTimer));
	const nameOf = $derived(new Map(people.map((p) => [p.id, p.name])));
	const namesOf = (ids: number[]) =>
		ids.flatMap((id) => nameOf.get(id) ?? []).sort((a, b) => a.localeCompare(b, 'de'));
	const MOST = 12;

	interface LayoutEvent {
		id: number;
		start: number;
		// Sichtbares Ende (mindestens minMinutes) für Layout und Höhe; für Jetzt/Vergangen zählt phaseOf.
		end: number;
		hasEnd: boolean;
		item: ScheduleItem;
		col: number;
		totalCols: number;
	}

	// Ueberlappende Ereignisse (z. B. parallele Programmpunkte an verschiedenen Orten)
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

	const hourSpan = $derived(range ?? hourRange(items, onMove ? 1 : 0));
	const gridStartHour = $derived(hourSpan[0]);
	const gridEndHour = $derived(hourSpan[1]);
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
				end: Math.max(Math.min(t.end ?? t.start + DEFAULT_LENGTH, 1440), t.start + minMinutes),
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

	const minutesAt = (e: MouseEvent) => gridStartHour * 60 + (e.offsetY / HOUR_HEIGHT) * 60;
	// Auf freier Fläche aufziehen: neuer Punkt mit Beginn und Ende
	let draw = $state.raw<{ x: number; fromY: number; from: number; to: number | null } | null>(null);
	const drawn = $derived(draw?.to == null ? null : drawSpan(draw.from, draw.to));
	function startDraw(e: PointerEvent) {
		swallowClick = false;
		if (e.button !== 0 || e.pointerType === 'touch') return;
		draw = { x: e.offsetX, fromY: e.pageY, from: minutesAt(e), to: null };
		(e.currentTarget as HTMLElement).setPointerCapture(e.pointerId);
	}
	function pullDraw(e: PointerEvent) {
		// Ein paar Pixel Zittern sind noch ein Klick
		if (!draw || (draw.to == null && Math.abs(e.pageY - draw.fromY) < 5)) return;
		swallowClick = true;
		// Nur im gezeigten Raster
		const to = Math.max(gridStartHour * 60, Math.min(gridEndHour * 60, minutesAt(e)));
		draw = { ...draw, to };
	}
	function endDraw() {
		const span = drawn;
		draw = null;
		// Das Zeitfeld kennt kein 24:00, Mitternacht ist dort 00:00
		if (span) onCreate?.(formatMinutes(span.start), formatMinutes(span.end));
	}
	function createAt(e: MouseEvent) {
		if (swallowClick) return;
		const minutes = minutesAt(e);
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
	{#if items.length === 0 && !range}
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
								role="img"
								class="ph-fill ph-info shrink-0 opacity-60"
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

		<div class="flex" use:wheelZoom style="height: {(gridEndHour - gridStartHour) * HOUR_HEIGHT}px">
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
			<!-- --room: rechts neben den Punkten bleibt Platz, um auch zu einer belegten Zeit etwas anzulegen -->
			<div
				class="relative flex-1 border-l border-base-300 min-w-0 {onCreate
					? 'lg:[--room:3rem]'
					: ''}"
			>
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
						title="Klicken oder aufziehen, um einen Programmpunkt anzulegen"
						onclick={createAt}
						onpointerdown={startDraw}
						onpointermove={pullDraw}
						onpointerup={endDraw}
						onpointercancel={() => (draw = null)}
					></button>
				{/if}
				{#each free as [a, b] (a)}
					<div
						class="border-success bg-success/20 pointer-events-none absolute inset-x-0 border-y"
						style="top: {((a - gridStartHour * 60) / 60) * HOUR_HEIGHT}px; height: {((b - a) / 60) *
							HOUR_HEIGHT}px"
					>
						<span class="text-base-content/75 px-2 text-xs">beide frei</span>
					</div>
				{/each}
				{#if drawn}
					<!-- Beginn und Ende über die ganze Breite, hinter den Punkten -->
					{#each [drawn.start, drawn.end] as m, n (n)}
						<div
							class="border-primary pointer-events-none absolute inset-x-0 border-t border-dashed"
							style="top: {((m - gridStartHour * 60) / 60) * HOUR_HEIGHT}px"
						></div>
					{/each}
				{/if}
				{#each laidOut as ev (ev.id)}
					{@const dragged = drag?.item.id === ev.id && drag.moved ? drag.now : null}
					{@const top = dragged?.start ?? ev.start}
					{@const bottom = dragged
						? Math.max(Math.min(dragged.end ?? top + DEFAULT_LENGTH, 1440), top + minMinutes)
						: ev.end}
					{@const time = dragged ? formatMinutes(dragged.start) : ev.item.time}
					{@const endTime = dragged
						? dragged.end != null && formatMinutes(dragged.end)
						: ev.hasEnd && ev.item.endTime}
					{@const hues = colorsOf(ev.item)}
					{@const tint = hues.length === 1 ? hues[0].color : 'var(--cal-0)'}
					{@const phase = isToday ? phaseOf(ev.item, nowMinutes) : null}
					<button
						type="button"
						class="calendar-item absolute overflow-hidden border py-0.5 pr-1.5 text-left {ev.item
							.info
							? 'border-dashed'
							: ''} {phase === 'current' ? 'calendar-now z-[1]' : ''}
						       {ev.id === openId ? 'outline-accent z-[1] outline-3' : ''}
						       {phase === 'past' && !dragged ? 'opacity-45' : ''}
						       {dragged ? 'z-[3] cursor-grabbing shadow-lg' : 'cursor-pointer'}"
						data-item={ev.id}
						data-strength={ev.item.info ? 0 : strength(ev.item.personIds.length)}
						style="--tint: {tint};
						       top: {((top - gridStartHour * 60) / 60) * HOUR_HEIGHT}px;
						       height: {((bottom - top) / 60) * HOUR_HEIGHT}px;
						       left: calc((100% - var(--room, 0px)) * {ev.col / ev.totalCols} + 2px);
						       width: calc((100% - var(--room, 0px)) / {ev.totalCols} - 4px);
						       padding-left: {6 + 4 * Math.max(1, hues.length)}px"
						aria-describedby={card?.item.id === ev.id ? cardId : undefined}
						onclick={(e) => {
							// detail 0 = Tastatur
							if (swallowClick && e.detail) return;
							hideCard();
							onOpen(ev.item);
						}}
						onpointerdown={(e) => grab(e, ev.item)}
						onpointermove={pull}
						onpointerup={drop}
						onpointercancel={() => (drag = null)}
						onpointerenter={(e) => {
							if (e.pointerType !== 'touch' && !drag) showCard(e.currentTarget, ev.item, HOVER_MS);
						}}
						onpointerleave={hideCard}
						onfocus={(e) => {
							if (e.currentTarget.matches(':focus-visible'))
								showCard(e.currentTarget, ev.item, 300);
						}}
						onblur={hideCard}
						use:fitText={`${ev.item.locationLabel ?? ''}${ev.item.personIds.length}${time}${endTime || ''}${ev.item.title}${HOUR_HEIGHT}`}
					>
						<!-- Ein Streifen je Farbe: Art oder Ort einer, Gruppe je Gruppe einer -->
						<span class="pointer-events-none absolute inset-y-0 left-0 flex" aria-hidden="true">
							{#each hues.length ? hues : [{ color: tint }] as hue, n (n)}<span
									class="border-base-100 w-1 border-r"
									style:background={hue.color}
								></span>{/each}
						</span>
						{#if movable(ev.item)}
							<span
								data-edge="start"
								class="absolute inset-x-0 top-0 h-2 cursor-ns-resize"
								aria-hidden="true"
							></span>
							<!-- Über Mitternacht liegt das Ende außerhalb des Rasters -->
							{#if (plannedEnd(ev.item) ?? 0) <= 1440}<span
									data-edge="end"
									class="absolute inset-x-0 bottom-0 h-2 cursor-ns-resize"
									aria-hidden="true"
								></span>{/if}
						{/if}
						<!-- Zeit und Titel in einem Textfluss: kurze Kästen zeigen so wenigstens die erste Zeile ganz,
						     längere umbrechen statt abzuschneiden. Volltext per Tooltip und Klick. -->
						<p class="leading-snug break-words">
							<span class="font-bold tabular-nums">
								{time}{#if endTime}–{endTime}{/if}
							</span>
							{#if ev.item.info}<i
									role="img"
									class="ph-fill ph-info text-[0.85em] opacity-60"
									title="Hinweis"
									aria-label="Hinweis"
								></i>{/if}
							{#if ev.item.chore}<i
									role="img"
									class="ph-duotone ph-broom text-[0.85em]"
									title="Aufgabe"
									aria-label="Aufgabe"
								></i>{/if}
							{#if isShuttle(ev.item)}<i
									role="img"
									class="ph-duotone ph-van text-[0.85em]"
									aria-label="Shuttle"
								></i>{/if}
							<span class={ev.item.info ? 'text-base-content/75' : 'font-medium'}>
								{ev.item.title}
							</span>
							{#if warned.has(ev.id)}<i
									role="img"
									class="ph-fill ph-warning text-caution text-[0.85em]"
									aria-label="Warnung"
								></i>{/if}
						</p>
						{#if ev.item.locationLabel || ev.item.personIds.length}
							<p data-meta class="text-base-content/75 truncate text-xs leading-snug">
								{#if ev.item.personIds.length}<i class="ph-duotone ph-user" aria-hidden="true"></i>
									<span class="sr-only">Personen:</span>{ev.item.personIds.length}{/if}
								{ev.item.locationLabel ?? ''}
							</p>
						{/if}
					</button>
				{/each}
				{#if draw && drawn}
					{@const y = (m: number) => ((m - gridStartHour * 60) / 60) * HOUR_HEIGHT}
					{@const minutes = drawn.end - drawn.start}
					<!-- Verdeckt nur die Stelle, an der gezogen wird -->
					<div
						class="bg-primary text-primary-content pointer-events-none absolute z-[3] flex w-32 flex-col overflow-hidden px-2 py-0.5 text-sm leading-snug shadow-lg"
						style="top: {y(drawn.start)}px; height: {Math.max(24, y(drawn.end) - y(drawn.start))}px;
						       left: clamp(2px, {draw.x - 16}px, calc(100% - 8rem - 2px))"
					>
						<span class="font-bold tabular-nums">
							{formatMinutes(drawn.start)}–{formatEnd(drawn.end)}
						</span>
						<span class="text-xs">
							{[
								minutes >= 60 && `${Math.floor(minutes / 60)} Std.`,
								minutes % 60 && `${minutes % 60} Min.`
							]
								.filter(Boolean)
								.join(' ')}
						</span>
					</div>
				{/if}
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

<!-- Esc bricht das Ziehen ab bzw. schließt die Karte, nicht das Seitenpanel -->
<svelte:window
	onkeydowncapture={(e) => {
		if (e.key !== 'Escape' || (!card && !drag?.moved && !drawn)) return;
		e.preventDefault();
		hideCard();
		draw = null;
		if (!drag?.saving) drag = null;
	}}
	onscroll={() => card && hideCard()}
/>

{#if card}
	{@const i = card.item}
	{@const lead = namesOf([...i.driverIds, ...i.responsibleIds])}
	{@const others =
		i.team ??
		namesOf(
			i.personIds.filter((id) => !i.driverIds.includes(id) && !i.responsibleIds.includes(id))
		)}
	<div
		id={cardId}
		role="tooltip"
		in:fly|global={{ x: card.from, duration: motion(150), easing: cubicOut }}
		out:fade|global={{ duration: motion(120) }}
		class="bg-base-100 border-base-300 pointer-events-none fixed z-40 flex w-72 flex-col gap-1.5 overflow-hidden border p-3 text-sm shadow-lg"
		style={card.style}
	>
		<p class="font-bold tabular-nums">
			{i.time}{#if i.endTime}–{i.endTime}{/if}
			{#if i.timeNote}<span class="font-normal">{i.timeNote}</span>{/if}
		</p>
		<p class="text-base leading-5 font-bold">{i.title}</p>
		{#if i.info}<p class="text-base-content/75">Hinweis, nur zur Info</p>{/if}
		{#if i.chore}<p class="text-base-content/75">Aufgabe</p>{/if}
		{#if i.locationLabel}<p>
				<i class="ph-duotone ph-map-pin mr-1" aria-hidden="true"></i>{i.locationLabel}
			</p>{/if}
		{#if i.vehicle}<p>
				<VehicleIcon vehicle={i.vehicle} class="mr-1" />{vehicleLabel(i.vehicle)}
			</p>{/if}
		{#if lead.length || i.responsible?.length}<p>
				<i
					class="ph-fill {i.driverIds.length ? 'ph-steering-wheel' : 'ph-crown'} mr-1"
					aria-hidden="true"
				></i>{i.driverIds.length
					? i.driverIds.length === 1
						? 'Fahrer*in'
						: 'Fahrer*innen'
					: 'Verantwortlich'}: {(lead.length ? lead : i.responsible!).join(', ')}
			</p>{/if}
		{#if i.personIds.length}<p>
				<i class="ph-duotone ph-users mr-1" aria-hidden="true"></i>{i.personIds.length}
				{i.personIds.length === 1 ? 'Person' : 'Personen'}{#if others.length}: {others
						.slice(0, MOST)
						.join(', ')}{#if others.length > MOST}{' '}und {others.length - MOST} weitere{/if}{/if}
			</p>{/if}
		{#each warned.get(i.id) ?? [] as text (text)}<p class="text-caution">
				<i class="ph-fill ph-warning mr-1" aria-hidden="true"></i>{text}
			</p>{/each}
	</div>
{/if}
