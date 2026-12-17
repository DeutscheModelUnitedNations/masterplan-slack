<script lang="ts">
	import { timeLabel, type Location, type Person, type ScheduleItem } from '$lib/types';
	import { indexLocations, locationCoords } from '$lib/locations';
	import { plannedEnd } from '$lib/positions';
	import { isShuttle } from '$lib/shuttles';
	import { fetchRoute, type Route } from '$lib/api/places';
	import LocationMap from './LocationMap.svelte';
	import { parseMinutes, toISODate } from '$lib/utils/dates';

	let {
		items,
		date = null,
		people = [],
		editable = false,
		emptyMessage = 'Noch keine Programmpunkte.',
		onEdit,
		onDelete,
		locations = []
	}: {
		items: ScheduleItem[];
		// ISO-Datum des Tages - ist es heute, zeigt der Kalender die aktuelle Uhrzeit an.
		date?: string | null;
		people?: Person[];
		editable?: boolean;
		emptyMessage?: string;
		onEdit?: (item: ScheduleItem) => void;
		onDelete?: (id: number) => void;
		// für die Shuttle-Route in der Detailansicht (Koordinaten des Startorts)
		locations?: Location[];
	} = $props();


	// px pro Stunde: 30 Minuten (Standardlänge ohne Endzeit) = 48px = zwei Textzeilen.
	const HOUR_HEIGHT = 96;
	// Kürzester Kasten (24px). Das Layout rechnet mit dieser sichtbaren Länge, sonst ragt ein
	// 10-Minuten-Punkt in den direkt folgenden hinein; Jetzt/Vergangen nutzen die echte Endzeit.
	const MIN_MINUTES = 15;

	interface LayoutEvent {
		id: number;
		start: number;
		// Sichtbares Ende (mindestens MIN_MINUTES) für Layout und Höhe ...
		end: number;
		// ... und das echte für Jetzt/Vergangen.
		realEnd: number;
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
		parsed.filter((p): p is { item: ScheduleItem; start: number; end: number | null } => p.start != null)
	);

	let gridStartHour = $derived.by(() => {
		if (withTime.length === 0) return 8;
		return Math.max(0, Math.floor(Math.min(...withTime.map((t) => t.start)) / 60));
	});
	let gridEndHour = $derived.by(() => {
		if (withTime.length === 0) return 20;
		const maxMin = Math.max(...withTime.map((t) => (t.end ?? t.start + 30)));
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
				realEnd: t.end ?? t.start + 30,
				hasEnd: t.end != null,
				item: t.item
			}))
		)
	);

	// ---- Jetzt-Markierung ------------------------------------------------
	let now = $state(new Date());
	$effect(() => {
		const timer = setInterval(() => (now = new Date()), 30_000);
		return () => clearInterval(timer);
	});

	let isToday = $derived(date != null && date === toISODate(now));
	let nowMinutes = $derived(now.getHours() * 60 + now.getMinutes());
	let nowInGrid = $derived(isToday && nowMinutes >= gridStartHour * 60 && nowMinutes <= gridEndHour * 60);
	let nowLabel = $derived(`${String(now.getHours()).padStart(2, '0')}:${String(now.getMinutes()).padStart(2, '0')}`);

	type Phase = 'past' | 'current' | 'upcoming';
	function phaseOf(ev: { start: number; realEnd: number }): Phase | null {
		if (!isToday) return null;
		if (ev.realEnd <= nowMinutes) return 'past';
		if (ev.start <= nowMinutes) return 'current';
		return 'upcoming';
	}

	let currentItems = $derived(laidOut.filter((ev) => !ev.item.info && phaseOf(ev) === 'current'));
	let nextItems = $derived.by(() => {
		const upcoming = laidOut.filter((ev) => !ev.item.info && phaseOf(ev) === 'upcoming');
		if (upcoming.length === 0) return [];
		const firstStart = Math.min(...upcoming.map((ev) => ev.start));
		return upcoming.filter((ev) => ev.start === firstStart);
	});

	let selected = $state<ScheduleItem | null>(null);
	// Detailansicht eines Shuttles: Route und Fahrtzeit zwischen Start und Ziel.
	let route = $state<Route | null>(null);
	$effect(() => {
		route = null;
		const item = selected;
		if (!item || !isShuttle(item) || item.fromLocationId == null || item.location?.lat == null || item.location.lng == null) return;
		const from = locationCoords(item.fromLocationId, indexLocations(locations));
		if (!from) return;
		const to = { lat: item.location.lat, lng: item.location.lng };
		let stale = false;
		fetchRoute(from, to).then((r) => {
			if (!stale) route = r;
		});
		return () => {
			stale = true;
		};
	});
	const routeFrom = $derived(
		selected && isShuttle(selected) && selected.fromLocationId != null ? locationCoords(selected.fromLocationId, indexLocations(locations)) : null
	);

	// Zu viel Text für den Kasten: Schrift stufenweise verkleinern, bis alles hineinpasst. Unter 10px
	// bleibt es lesbar und wird abgeschnitten (Volltext per Tooltip/Klick). Misst neu, wenn sich die
	// Kastengröße (Fensterbreite, Spalten) oder der Text ändert.
	const FONT_STEPS = [14, 12, 11, 10];
	function fitText(node: HTMLElement, _text: string) {
		const fit = () => {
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

	function personName(id: number) {
		return people.find((p) => p.id === id)?.name ?? `#${id}`;
	}
</script>

<div class="flex flex-col gap-2">
	{#if items.length === 0}
		<p class="text-sm text-base-content/60">{emptyMessage}</p>
	{:else}
		{#if isToday && (currentItems.length > 0 || nextItems.length > 0)}
			<div class="flex flex-col sm:flex-row gap-2">
				{#if currentItems.length > 0}
					<div class="flex-1 border border-error/40 bg-error/10 px-3 py-2 text-sm">
						<div class="text-xs font-semibold uppercase tracking-wide text-error">Jetzt</div>
						{#each currentItems as ev (ev.id)}
							<button type="button" class="block text-left font-medium hover:underline" onclick={() => (selected = ev.item)}>
								{ev.item.title}
								{#if ev.item.location}<span class="font-normal text-base-content/60">· {ev.item.locationLabel ?? ev.item.location.name}</span>{/if}
							</button>
						{/each}
					</div>
				{/if}
				{#if nextItems.length > 0}
					<div class="flex-1 border border-base-300 bg-base-200/60 px-3 py-2 text-sm">
						<div class="text-xs font-semibold uppercase tracking-wide text-base-content/60">
							Als Nächstes · {nextItems[0].item.time}
						</div>
						{#each nextItems as ev (ev.id)}
							<button type="button" class="block text-left font-medium hover:underline" onclick={() => (selected = ev.item)}>
								{ev.item.title}
								{#if ev.item.location}<span class="font-normal text-base-content/60">· {ev.item.locationLabel ?? ev.item.location.name}</span>{/if}
							</button>
						{/each}
					</div>
				{/if}
			</div>
		{/if}

		{#if withoutTime.length > 0}
			<div class="flex flex-col gap-1">
				{#each withoutTime as item (item.id)}
					<button
						type="button"
						class="flex items-center gap-2 text-left text-sm border border-base-300 px-2 py-1 hover:bg-base-200"
						onclick={() => (selected = item)}
					>
						<span class="badge badge-ghost badge-sm shrink-0">{item.timeNote ?? 'ohne Zeit'}</span>
						{#if item.info}<i class="fa-solid fa-circle-info shrink-0 opacity-60" title="Hinweis" aria-label="Hinweis"></i>{/if}
						<span class="{item.info ? 'text-base-content/75' : 'font-medium'} truncate">{item.title}</span>
						{#if item.teamInfo}<span class="badge badge-ghost badge-xs shrink-0">Team-Info</span>{/if}
					</button>
				{/each}
			</div>
		{/if}

		<div class="flex" style="height: {(gridEndHour - gridStartHour) * HOUR_HEIGHT}px">
			<div class="relative w-12 shrink-0">
				{#each hours as h (h)}
					<span
						class="absolute right-2 -translate-y-1/2 text-xs text-base-content/50
						       {nowInGrid && Math.abs(h * 60 - nowMinutes) < 12 ? 'invisible' : ''}"
						style="top: {(h - gridStartHour) * HOUR_HEIGHT}px"
					>
						{String(h).padStart(2, '0')}:00
					</span>
				{/each}
				{#if nowInGrid}
					<span
						class="absolute right-1 -translate-y-1/2 z-[1] text-[11px] font-mono font-semibold text-base-100 bg-error px-1 rounded"
						style="top: {(nowMinutes - gridStartHour * 60) / 60 * HOUR_HEIGHT}px"
					>
						{nowLabel}
					</span>
				{/if}
			</div>
			<div class="relative flex-1 border-l border-base-300 min-w-0">
				{#each hours as h (h)}
					<div class="absolute left-0 right-0 border-t border-base-300/60" style="top: {(h - gridStartHour) * HOUR_HEIGHT}px"></div>
				{/each}
				{#each laidOut as ev (ev.id)}
					{@const phase = phaseOf(ev)}
					<button
						type="button"
						class="absolute border text-left px-1.5 py-0.5 overflow-hidden transition-colors
						       {ev.item.info
							? 'border-dashed border-base-content/30 bg-base-100 hover:bg-base-200'
							: phase === 'current'
							? 'border-error bg-error/15 hover:bg-error/25 ring-2 ring-error/40 z-[1]'
							: 'border-primary/40 bg-primary/10 hover:bg-primary/20'}
						       {phase === 'past' ? 'opacity-45' : ''}"
						style="top: {(ev.start - gridStartHour * 60) / 60 * HOUR_HEIGHT}px;
						       height: {(ev.end - ev.start) / 60 * HOUR_HEIGHT}px;
						       left: calc({(ev.col / ev.totalCols) * 100}% + 2px);
						       width: calc({100 / ev.totalCols}% - 4px);"
						title="{ev.item.time}{ev.hasEnd ? `–${ev.item.endTime}` : ''} {ev.item.title}"
						onclick={() => (selected = ev.item)}
						use:fitText={`${ev.item.time}${ev.item.endTime ?? ''}${ev.item.title}`}
					>
						<!-- Zeit und Titel in einem Textfluss: kurze Kästen zeigen so wenigstens die erste Zeile ganz,
						     längere umbrechen statt abzuschneiden. Volltext per Tooltip und Klick. -->
						<p class="leading-snug break-words">
							<span class="font-mono text-[0.85em] text-primary">{ev.item.time}{#if ev.hasEnd}–{ev.item.endTime}{/if}</span>
							{#if ev.item.info}<i class="fa-solid fa-circle-info text-[0.85em] opacity-60" title="Hinweis" aria-label="Hinweis"></i>{/if}
							<span class={ev.item.info ? 'text-base-content/75' : 'font-medium'}>{ev.item.title}</span>
						</p>
					</button>
				{/each}
				{#if nowInGrid}
					<div
						class="absolute left-0 right-0 z-[2] pointer-events-none"
						style="top: {(nowMinutes - gridStartHour * 60) / 60 * HOUR_HEIGHT}px"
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

{#if selected}
	<div class="modal modal-open">
		<div class="modal-box">
			<h3 class="font-bold text-lg mb-1">{selected.title}</h3>
			<p class="text-sm text-base-content/60 mb-3 font-mono">
				{timeLabel(selected) || '–'}
			</p>

			{#if selected.info}
				<span class="badge badge-ghost badge-sm mb-3"><i class="fa-solid fa-circle-info" aria-hidden="true"></i> Hinweis</span>
			{/if}
			{#if selected.teamInfo}
				<span class="badge badge-ghost badge-sm mb-3">Team-Info</span>
			{/if}

			{#if selected.location}
				<div class="mb-3">
					<div class="font-semibold text-sm mb-1 flex items-center gap-1">
						<i class="fa-solid fa-location-dot text-base-content/60"></i>
						{selected.locationLabel ?? selected.location.name}
					</div>
					{#if selected.location.lat != null && selected.location.lng != null}
						<LocationMap
							lat={selected.location.lat}
							lng={selected.location.lng}
							height={routeFrom ? '220px' : '160px'}
							from={routeFrom}
							line={route?.coordinates ?? null}
						/>
						{#if route}
							<span class="text-sm">
								<i class="fa-solid fa-car-side text-primary mr-1" aria-hidden="true"></i>Fahrtzeit ca. <strong>{Math.max(1, Math.round(route.duration / 60))} Min.</strong>
								<span class="opacity-60">· {(route.distance / 1000).toLocaleString('de-DE', { maximumFractionDigits: 1 })} km mit dem Auto</span>
							</span>
						{/if}
					{/if}
				</div>
			{/if}

			{#if people.length > 0 && selected.personIds.length > 0}
				<div>
					<div class="font-semibold text-sm mb-1 flex items-center gap-1">
						<i class="fa-solid fa-users text-base-content/60"></i>
						Personen
					</div>
					<div class="flex flex-wrap gap-1">
						{#each selected.personIds as pid (pid)}
							<span class="badge badge-outline badge-sm">{personName(pid)}</span>
						{/each}
					</div>
				</div>
			{/if}

			<div class="modal-action">
				{#if editable}
					<button
						class="btn btn-ghost text-error"
						onclick={() => {
							onDelete?.(selected!.id);
							selected = null;
						}}
					>
						<i class="fa-solid fa-trash"></i> Löschen
					</button>
					<button
						class="btn btn-outline"
						onclick={() => {
							onEdit?.(selected!);
							selected = null;
						}}
					>
						<i class="fa-solid fa-pen"></i> Bearbeiten
					</button>
				{/if}
				<button class="btn" onclick={() => (selected = null)}>Schließen</button>
			</div>
		</div>
		<button class="modal-backdrop" onclick={() => (selected = null)} aria-label="Schließen"></button>
	</div>
{/if}
