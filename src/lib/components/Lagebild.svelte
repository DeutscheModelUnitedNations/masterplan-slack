<!--
	Lagebild: wer gerade wo ist (aus Startorten und Shuttles, siehe #lib/positions), Warnungen, die
	Shuttles des Tages zum Abhaken und die Startorte. Lädt bei jeder Änderung neu (Signal
	vom Server) und einmal pro Minute, weil Verspätungen allein durch die Uhrzeit entstehen.
-->
<script lang="ts">
	import { ask, change } from '#lib/api/raw.ts';
	import { onMount, tick, untrack } from 'svelte';
	import { fetchDays, fetchItems } from '#lib/api/schedule.ts';
	import { client } from '#lib/api/rumbleClient/client.ts';
	import { act } from '#lib/api/call.ts';
	import { fetchVehicles } from '#lib/api/places.ts';
	import { ancestry, indexLocations, locationTree } from '#lib/locations.ts';
	import { presenceChanges, presentAt, presentOn } from '#lib/presence.ts';
	import {
		groupWarnings,
		plannedPosition,
		type Position,
		type Warning,
		type WarningKind,
		type WarningPart
	} from '#lib/positions.ts';
	import type { ShuttleSlackMode } from '#lib/shuttleSlack.ts';
	import { toISODate } from '#lib/utils/dates.ts';
	import type { Group, Location, Person, ScheduleDay, ScheduleItem, Vehicle } from '#lib/types.ts';
	import { confirmDialog } from '#lib/utils/dialogs.svelte.ts';
	import { leavePanel } from '#lib/utils/panel.ts';
	import { filterOptions, selectionOf } from '#lib/filter.ts';
	import {
		filterKeys,
		navigate,
		param,
		setFilter,
		useDay,
		useOpen
	} from '#lib/utils/url.svelte.ts';
	import DayTabs from './DayTabs.svelte';
	import DayStarts from './DayStarts.svelte';
	import ShuttleCard from './ShuttleCard.svelte';
	import DayMovements from './DayMovements.svelte';
	import ItemPanel from './ItemPanel.svelte';
	import FilterLink from './FilterLink.svelte';
	import Fold from './Fold.svelte';
	import PersonFilter from './PersonFilter.svelte';
	import PageHead from './PageHead.svelte';
	import Segmented from './Segmented.svelte';
	import SidePanel from './SidePanel.svelte';
	import DayChart from './DayChart.svelte';
	import VehiclesEditor from './VehiclesEditor.svelte';

	let {
		people,
		locations,
		groups,
		eventId,
		refreshKey = 0,
		live = false,
		canEdit,
		canEditSchedule = false,
		canSendLive = false,
		canSendTest = false
	}: {
		people: Person[];
		locations: Location[];
		groups: Group[];
		eventId: number | null;
		refreshKey?: number;
		// Live-Verbindung steht
		live?: boolean;
		canEdit: boolean;
		// schedule.edit: Stift an jeder Fahrt öffnet den Programmpunkt-Dialog hier im Lagebild
		canEditSchedule?: boolean;
		// slack.send_live: darf (mit shuttles.edit) die automatischen Slack-Nachrichten einschalten
		canSendLive?: boolean;
		// slack.send_test: darf im Testmodus Nachrichten von Hand auslösen
		canSendTest?: boolean;
	} = $props();

	interface Lage {
		lateMinutes: number;
		positions: ({ personId: number } & Position)[];
		starts: { personId: number; locationId: number | null }[];
		warnings: (Warning & { muted: boolean })[];
		shuttles: ScheduleItem[];
		slack: {
			mode: ShuttleSlackMode;
			leadMinutes: number;
			alertChannel: string | null;
			unreachable: { personId: number; reason: 'no_email' | 'not_in_slack' }[];
			noEmails: boolean;
		};
	}

	let days = $state<ScheduleDay[]>([]);
	const chosen = useDay(() => days);
	const dayId = $derived(chosen.id);
	const day = $derived(days.find((d) => d.id === dayId) ?? null);
	let lage = $state<Lage | null>(null);
	let loadedAt = $state<Date | null>(null);
	// Ansichten stehen in der URL; ohne Angabe „Jetzt“
	const VIEWS = {
		now: 'Jetzt',
		fahrplan: 'Fahrplan',
		belegung: 'Belegung',
		wege: 'Wege',
		startorte: 'Startorte',
		fahrzeuge: 'Fahrzeuge'
	} as const;
	type View = keyof typeof VIEWS;
	const mode = $derived.by<View>(() => {
		const v = param('ansicht');
		return v && v in VIEWS ? (v as View) : 'now';
	});
	const show = (v: View) => navigate({ ansicht: v === 'now' ? null : v });
	let showSettings = $state(false);
	async function selectDay(id: number | null) {
		if (id !== dayId && (await leavePanel())) navigate({ tag: id });
	}
	// Fahrt oder Programmpunkt im Seitenpanel bearbeiten; `all` = alle Punkte des Tages für die Hinweise.
	async function edit(item: ScheduleItem, all: ScheduleItem[] = []) {
		if (!(await leavePanel())) return;
		// Alle Punkte des Tages, nicht nur Fahrten: sonst fehlten in der Personenauswahl die Termine
		if (!all.length) all = await fetchItems(item.dayId, locations);
		editingDayItems = all;
		editing = item;
		navigate({ offen: item.id });
	}
	// Zeitleiste in „Wer ist wo“: gewählte Uhrzeit in Minuten (laut Plan), null = live
	let scrub = $state<number | null>(null);
	let editing = $state<ScheduleItem | null>(null);
	let editingDayItems = $state<ScheduleItem[]>([]);
	// Der Filter gilt in allen Ansichten
	const picked = $derived(filterKeys());
	const selection = $derived(selectionOf(picked, groups, locations));
	let vehicles = $state<Vehicle[]>([]);
	// Nach Orten sucht nur der Tab „Fahrzeuge“; ein mitgebrachter Ort bleibt aber überall als Filter lesbar
	const byPlace = $derived(mode === 'fahrzeuge' || picked.some((k) => k[0] === 'o'));
	const options = $derived(
		filterOptions({ people, groups, vehicles, locations: byPlace ? locations : [] })
	);
	let openTrip = $state<number | null>(null);

	// Programmpunkt in einer Warnung: mit schedule.edit der Dialog; bei Verspätung (oder ohne Recht)
	// die Fahrt im Tagesverlauf aufgeklappt, dort wird abgehakt.
	const LATE = ['late_departure', 'late_arrival'];
	const shuttle = (itemId: number) => lage?.shuttles.find((s) => s.id === itemId) ?? null;
	const editsItem = (kind: WarningKind) => canEditSchedule && !LATE.includes(kind);
	const linkable = (kind: WarningKind, part: WarningPart) =>
		typeof part !== 'string' &&
		('personId' in part || editsItem(kind) || shuttle(part.itemId) != null);
	async function follow(kind: WarningKind, part: WarningPart) {
		if (typeof part === 'string' || !day) return;
		if ('personId' in part) {
			navigate({ ansicht: 'wege', filter: `p${part.personId}` });
			return;
		}
		if (editsItem(kind)) {
			const all = await fetchItems(day.id, locations);
			const item = all.find((i) => i.id === part.itemId);
			if (item) {
				edit(item, all);
				return;
			}
		}
		if (!shuttle(part.itemId)) return;
		openTrip = part.itemId;
		await show('fahrplan');
		await tick();
		document
			.getElementById(`trip-${part.itemId}`)
			?.scrollIntoView({ block: 'center', behavior: 'smooth' });
	}

	// Die Seite baut das Lagebild je Veranstaltung neu auf, `eventId` ändert sich hier also nicht.
	onMount(async () => {
		if (!eventId) return;
		fetchVehicles(eventId).then((v) => (vehicles = v));
		days = await fetchDays(eventId);
	});
	// Aus einem Link: auch Punkte, die keine Fahrt sind (aus den Warnungen geöffnet).
	let linked = $state.raw<ScheduleItem[]>([]);
	$effect(() => {
		const id = canEditSchedule && param('offen') ? dayId : null;
		if (id)
			fetchItems(
				id,
				untrack(() => locations)
			).then((rows) => (linked = rows));
	});
	useOpen(
		() => linked.filter((i) => i.dayId === dayId),
		() => editing?.id,
		(item) => edit(item, linked)
	);

	async function load() {
		const id = dayId;
		if (!id) return;
		const now = new Date();
		const data = await ask<Lage>('lagebild', {
			dayId: id,
			today: toISODate(now),
			minutes: now.getHours() * 60 + now.getMinutes()
		});
		if (id !== dayId) return;
		const at = (v: Date | string | null) => (v ? new Date(v) : null);
		lage = {
			...data,
			shuttles: data.shuttles.map((i) => ({
				...i,
				departedAt: at(i.departedAt),
				arrivedAt: at(i.arrivedAt)
			}))
		};
		loadedAt = now;
	}
	$effect(() => {
		dayId;
		lage = null;
		scrub = null;
		alertResult = '';
		load();
		const timer = setInterval(load, 60_000);
		return () => clearInterval(timer);
	});

	// Hochgezählt von der Seite, sobald der Server eine Änderung meldet.
	$effect(() => {
		if (refreshKey) untrack(load);
	});

	const index = $derived(indexLocations(locations));
	const nameOf = $derived(new Map(people.map((p) => [p.id, p.name])));
	// Bei gewählten Fahrzeugen zählt, wer an dem Tag darin sitzt.
	const ofVehicle = (s: ScheduleItem) =>
		!selection.vehicles || (s.vehicleId != null && selection.vehicles.has(s.vehicleId));
	const inFilter = $derived.by(() => {
		const { people: ids, vehicles: chosen } = selection;
		const riders =
			chosen && new Set((lage?.shuttles ?? []).filter(ofVehicle).flatMap((s) => s.personIds));
		return (personId: number | null) =>
			personId == null || ((!ids || ids.has(personId)) && (!riders || riders.has(personId)));
	});
	const nowMinutes = $derived(
		loadedAt && day?.date === toISODate(loadedAt)
			? loadedAt.getHours() * 60 + loadedAt.getMinutes()
			: null
	);
	const startOf = $derived(new Map((lage?.starts ?? []).map((x) => [x.personId, x.locationId])));
	// Wer nicht anwesend ist, taucht nicht auf. Ohne Uhrzeit: wer an dem Tag überhaupt da ist.
	const presencesOf = $derived(new Map(people.map((p) => [p.id, p.presences])));
	const present = (id: number, at: number | null) => {
		const mine = presencesOf.get(id);
		return at == null ? presentOn(mine, day?.date ?? null) : presentAt(mine, day?.date ?? null, at);
	};
	const liveNow = $derived((lage?.positions ?? []).filter((p) => present(p.personId, nowMinutes)));
	const positions = $derived(liveNow.filter((p) => inFilter(p.personId)));
	// Alle, die im Lauf des Tages da sind
	const dayIds = $derived(
		(lage?.positions ?? []).map((p) => p.personId).filter((id) => inFilter(id) && present(id, null))
	);
	// Wo alle sind: live oder laut Plan zur gewählten Uhrzeit.
	const everyone = $derived.by(() => {
		const at = scrub;
		if (at == null || !lage) return liveNow;
		const { shuttles } = lage;
		return lage.positions
			.filter((p) => present(p.personId, at))
			.map(({ personId }) => ({
				personId,
				...plannedPosition(startOf.get(personId) ?? null, shuttles, personId, at)
			}));
	});
	const shown = $derived(everyone.filter((p) => inFilter(p.personId)));
	const whereIs = $derived.by(() => {
		const map = new Map(everyone.map((p) => [p.personId, p]));
		return (key: string) => {
			if (key[0] !== 'p') return;
			const p = map.get(Number(key.slice(1)));
			return p?.kind === 'at'
				? (index.get(p.locationId)?.name ?? '')
				: p?.kind === 'transit'
					? 'unterwegs'
					: p
						? 'Ort nicht bekannt'
						: 'abwesend';
		};
	});
	// Personen je Ort, und Zählung inklusive aller Unterorte.
	const here = $derived.by(() => {
		const map = new Map<number, number[]>();
		for (const p of shown)
			if (p.kind === 'at') map.set(p.locationId, [...(map.get(p.locationId) ?? []), p.personId]);
		return map;
	});
	const total = $derived.by(() => {
		const map = new Map<number, number>();
		for (const [loc, ids] of here)
			for (const a of ancestry(loc, index)) map.set(a.id, (map.get(a.id) ?? 0) + ids.length);
		return map;
	});
	const transit = $derived.by(() => {
		const map = new Map<number, number[]>();
		for (const p of shown)
			if (p.kind === 'transit') map.set(p.itemId, [...(map.get(p.itemId) ?? []), p.personId]);
		return map;
	});
	// Karten: je oberster Ort mit seinen besetzten Unterorten (locationTree ist in Baum-Reihenfolge).
	const cards = $derived.by(() => {
		const out: { root: Location; subs: { loc: Location; depth: number }[] }[] = [];
		for (const t of locationTree(locations).filter(({ loc }) => total.get(loc.id))) {
			if (t.depth === 0) out.push({ root: t.loc, subs: [] });
			else out.at(-1)?.subs.push(t);
		}
		return out;
	});
	const byTime = (a: ScheduleItem, b: ScheduleItem) =>
		(a.time ?? '99').localeCompare(b.time ?? '99') || a.sortOrder - b.sortOrder;
	const trips = $derived(
		(lage?.shuttles ?? []).filter((s) => s.personIds.some(inFilter)).sort(byTime)
	);
	const listed = $derived(trips.filter(ofVehicle));
	const moving = $derived(listed.filter((s) => s.departedAt && !s.arrivedAt));
	// Überfällige stehen schon in den Warnungen, sonst verdeckten vergessene Fahrten die nächsten.
	const late = $derived(
		new Set((lage?.warnings ?? []).filter((w) => LATE.includes(w.kind)).map((w) => w.itemId))
	);
	const upcoming = $derived(
		listed.filter((s) => !s.departedAt && (nowMinutes == null || !late.has(s.id)))
	);
	const NEXT = 3;
	const unknown = $derived(shown.filter((p) => p.kind === 'unknown').map((p) => p.personId));
	const warnings = $derived(
		(lage?.warnings ?? []).filter((w) =>
			w.personIds ? w.personIds.some(inFilter) : inFilter(w.personId)
		)
	);
	const active = $derived(
		groupWarnings(
			warnings.filter((w) => !w.muted && w.kind !== 'double_booked' && !LATE.includes(w.kind))
		)
	);
	const overdue = $derived(
		groupWarnings(warnings.filter((w) => !w.muted && LATE.includes(w.kind)))
	);
	const doubles = $derived(
		groupWarnings(warnings.filter((w) => !w.muted && w.kind === 'double_booked'))
	);
	const warningCount = $derived(overdue.length + active.length + doubles.length);
	function showWarnings() {
		const el = document.getElementById('warnungen') as HTMLDetailsElement | null;
		if (!el) return;
		el.open = true;
		el.scrollIntoView({ behavior: 'smooth' });
	}
	const FEW = 5;
	let allWarnings = $state(false);
	const muted = $derived(warnings.filter((w) => w.muted));

	async function mute(keys: string[], on: boolean) {
		const ok = await act(async () => {
			for (const key of keys)
				await client.mutate.muteWarning({ __args: { eventId: eventId!, key, muted: on } });
		});
		// Auch nach einem Fehler: ein Teil kann schon gespeichert sein.
		if (ok || keys.length > 1) load();
	}
	async function setLate(value: string) {
		const minutes = Number(value);
		if (
			eventId &&
			(await act(() =>
				client.mutate.setShuttleLateMinutes({ __args: { eventId: eventId!, minutes } })
			))
		)
			load();
	}
	async function setSlack(next: ShuttleSlackMode, leadMinutes: number) {
		if (!eventId) return;
		if (
			next === 'live' &&
			lage?.slack.mode !== 'live' &&
			!(await confirmDialog({
				title: 'Slack-Nachrichten für alle einschalten?',
				text: 'Ab jetzt bekommen alle Mitfahrenden vor jeder Fahrt automatisch eine Slack-Nachricht.',
				confirmLabel: 'Einschalten'
			}))
		)
			return void slackReset++;
		await act(() =>
			client.mutate.setShuttleSlack({ __args: { eventId: eventId!, mode: next, leadMinutes } })
		);
		// Auch nach einem Fehler: die Auswahl soll den echten Stand zeigen.
		await load();
		slackReset++;
	}
	// Hochzählen setzt die Felder auf den gespeicherten Stand zurück (z.B. nach einer Ablehnung), ohne dass
	// ein Live-Update eine laufende Eingabe löscht.
	let slackReset = $state(0);
	async function setAlertChannel(channel: string) {
		if (eventId)
			await act(() =>
				client.mutate.setShuttleAlertChannel({ __args: { eventId: eventId!, channel } })
			);
		await load();
		slackReset++;
	}
	let alertResult = $state('');
	async function testAlerts() {
		alertResult = '…';
		const sent = await act(async () => {
			const n = await change<number>('sendShuttleAlertTest', { dayId: dayId! });
			alertResult = n ? `${n} gesendet` : 'Für diesen Tag gibt es nichts zu melden';
		});
		if (!sent) alertResult = '';
	}
	const slackTest = $derived(canEdit && canSendTest && lage?.slack.mode === 'test');
	const unreachable = $derived((lage?.slack.unreachable ?? []).filter((u) => inFilter(u.personId)));
	// Schlüssel „vehicle_away:<Fahrt>:…“: Leerfahrt davor anlegen, dann neu laden
	// „Leerfahrt anlegen“: neuer Punkt, vom Server vorausgefüllt; gespeichert wird erst im Dialog
	let transfer = $state<Partial<ScheduleItem> | null>(null);
	async function addTransfer(itemId: number) {
		let draft: Partial<ScheduleItem> | null = null;
		if (
			!(await act(
				async () => (draft = await ask<Partial<ScheduleItem>>('transferDraft', { itemId }))
			)) ||
			!draft
		)
			return;
		if (!(await leavePanel())) return;
		editing = null;
		transfer = draft;
	}
	const clock = (d: Date) => d.toLocaleTimeString('de-DE', { hour: '2-digit', minute: '2-digit' });
</script>

{#snippet warningRow(w: (typeof active)[number])}
	<li class="border-base-300 flex items-start gap-3 border-b py-2.5 text-sm">
		<i class="ph-fill ph-warning text-caution mt-0.5" aria-hidden="true"></i>
		<span class="min-w-0 flex-1">
			{#each w.parts as part, pi (pi)}
				{#if typeof part === 'string'}{part}{:else if linkable(w.kind, part)}<button
						type="button"
						class="link link-hover text-left font-semibold"
						title={'personId' in part
							? 'Wege dieser Person'
							: editsItem(w.kind)
								? 'Bearbeiten'
								: 'Fahrt öffnen'}
						onclick={() => follow(w.kind, part)}
					>
						{part.text}
					</button>{:else}{part.text}{/if}
			{/each}
		</span>
		{#if w.kind === 'vehicle_away' && canEditSchedule}
			<button class="btn btn-outline btn-xs shrink-0" onclick={() => addTransfer(w.itemId)}>
				Leerfahrt anlegen
			</button>
		{/if}
		{#if canEdit}
			<button
				class="btn btn-ghost btn-xs btn-square"
				onclick={() => mute(w.keys, true)}
				title="Stummschalten"
				aria-label="Diese Warnung stummschalten"
			>
				<i class="ph-duotone ph-bell-slash" aria-hidden="true"></i>
			</button>
		{/if}
	</li>
{/snippet}

{#snippet names(ids: number[])}
	<ul class="text-base-content/85 gap-x-4 text-sm leading-6 [column-width:10rem]">
		{#each [...ids].sort( (a, b) => (nameOf.get(a) ?? '').localeCompare(nameOf.get(b) ?? '', 'de') ) as id (id)}
			<li class="truncate"><FilterLink kind="p" {id}>{nameOf.get(id) ?? `#${id}`}</FilterLink></li>
		{/each}
	</ul>
{/snippet}

{#snippet place(title: string, icon: string, color: string, n: number, id: number | null = null)}
	<div class="flex items-baseline gap-3">
		<i class="ph-duotone {icon} {color} w-5 text-center" aria-hidden="true"></i>
		<h3 class="min-w-0 flex-1 text-lg leading-6 font-bold">
			<FilterLink kind="o" {id}>{title}</FilterLink>
		</h3>
		<span class="text-lg">{n}</span>
	</div>
{/snippet}

<PageHead
	help="lage"
	title="Lagebild"
	text="Wer gerade wo ist, berechnet aus Startorten und Shuttles."
>
	{#if loadedAt}
		<span
			class="text-base-content/70 text-sm"
			title={live
				? 'Änderungen erscheinen sofort'
				: 'Keine Live-Verbindung, aktualisiert sich einmal pro Minute'}
		>
			{#if live}<i
					class="ph-fill ph-circle text-success mr-1 align-middle text-[0.5rem]"
					aria-hidden="true"
				></i>{/if}{live ? 'Live, Stand' : 'Stand'}
			{clock(loadedAt)}
		</span>
		<button
			class="btn btn-ghost btn-sm btn-square"
			onclick={load}
			aria-label="Aktualisieren"
			title="Aktualisieren"
		>
			<i class="ph-bold ph-arrows-clockwise" aria-hidden="true"></i>
		</button>
	{/if}
	{#if canEdit && lage}
		<button
			class="btn btn-outline btn-sm"
			onclick={async () => (await leavePanel()) && (showSettings = true)}
		>
			<i class="ph-duotone ph-gear" aria-hidden="true"></i> Einstellungen
			{#if lage.slack.mode !== 'off'}<span
					class="badge badge-sm {lage.slack.mode === 'live' ? 'badge-success' : 'badge-ghost'}"
				>
					Slack {lage.slack.mode === 'live' ? 'an' : 'Test'}
				</span>{/if}
		</button>
	{/if}
</PageHead>

{#if !eventId}
	<p class="text-base-content/70 text-sm">Wähle zuerst links eine Veranstaltung.</p>
{:else}
	<DayTabs {days} bind:selectedId={() => dayId, selectDay} />
	{#if day}
		<div class="flex flex-wrap items-start gap-3">
			<Segmented
				label="Ansicht"
				value={mode}
				onchange={show}
				options={Object.entries(VIEWS).map(([id, label]) => ({ id: id as View, label }))}
			/>
			<div class="flex min-w-0 flex-1 flex-wrap gap-2">
				<PersonFilter
					{options}
					bind:picked={() => picked, setFilter}
					hint={mode === 'now' ? whereIs : undefined}
					placeholder={mode === 'fahrzeuge' ? 'Fahrzeug, Ort oder Person' : undefined}
				/>
				{#if mode === 'now' && warningCount}
					<button
						data-tour="warnungen"
						class="btn btn-ghost btn-sm text-caution sm:ml-auto"
						onclick={showWarnings}
					>
						<i class="ph-fill ph-warning" aria-hidden="true"></i>
						{warningCount}
						{warningCount === 1 ? 'Warnung' : 'Warnungen'}
					</button>
				{/if}
			</div>
		</div>

		{#if !lage}
			<span class="loading loading-spinner loading-sm"></span>
		{:else if mode === 'fahrzeuge'}
			<VehiclesEditor
				{eventId}
				date={day.date}
				shuttles={lage.shuttles}
				{selection}
				{index}
				now={nowMinutes}
				{canEdit}
				onChange={async () => {
					vehicles = await fetchVehicles(eventId!);
					await load();
				}}
				onEditItem={canEditSchedule ? (item) => edit(item) : undefined}
				transfers={lage.warnings
					.filter((w) => w.kind === 'vehicle_away' && !w.muted)
					.map((w) => ({
						itemId: w.itemId,
						text: w.text,
						at: w.locationId != null ? (index.get(w.locationId)?.name ?? null) : null
					}))}
				onTransfer={canEditSchedule ? addTransfer : undefined}
			/>
		{:else if mode === 'startorte'}
			{#key day.id}
				<DayStarts
					{day}
					{days}
					{people}
					{groups}
					{locations}
					filter={inFilter}
					{canEdit}
					onChange={load}
					planned={startOf}
				/>
			{/key}
		{:else if mode !== 'now'}
			<DayMovements
				view={mode}
				date={day?.date ?? null}
				shuttles={lage.shuttles}
				starts={lage.starts}
				late={nowMinutes == null ? new Set() : late}
				{people}
				{locations}
				filter={inFilter}
				showTrip={ofVehicle}
				{canEdit}
				{slackTest}
				onChange={load}
				onEditItem={canEditSchedule ? (item) => edit(item) : undefined}
				bind:openTrip
				now={nowMinutes}
			/>
		{:else}
			<DayChart
				bind:value={scrub}
				shuttles={trips}
				starts={startOf}
				personIds={dayIds}
				{present}
				changes={dayIds.flatMap((id) =>
					presenceChanges(presencesOf.get(id) ?? [], day?.date ?? null)
				)}
				{index}
				counts={total}
				liveIds={positions.flatMap((p) => (p.kind === 'at' ? [p.locationId] : []))}
				summary="{shown.filter((p) => p.kind === 'transit').length} unterwegs{unknown.length
					? `, ${unknown.length} ohne bekannten Ort`
					: ''}"
				now={nowMinutes}
			/>

			<Fold id="wer-ist-wo" title="Wer ist wo" count={shown.length}>
				{#each [...transit] as [itemId, ids] (itemId)}
					{@const sh = lage.shuttles.find((s) => s.id === itemId)}
					<article
						class="border-base-300 grid gap-x-8 gap-y-1 border-b py-3 sm:grid-cols-[17rem_minmax(0,1fr)]"
					>
						{@render place(sh?.locationLabel ?? 'Shuttle', 'ph-van', 'text-caution', ids.length)}
						<div class="flex min-w-0 flex-col gap-1 pl-8 sm:pl-0">
							<span class="text-caution text-sm">
								Unterwegs{#if scrub != null}{#if sh?.endTime}{` bis ${sh.endTime}`}{/if}{:else if sh?.departedAt}{` seit ${clock(sh.departedAt)}`}{/if}
							</span>
							{@render names(ids)}
						</div>
					</article>
				{/each}
				{#if unknown.length}
					<article
						class="border-base-300 grid gap-x-8 gap-y-1 border-b py-3 sm:grid-cols-[17rem_minmax(0,1fr)]"
					>
						{@render place('Ort nicht bekannt', 'ph-question', 'text-caution', unknown.length)}
						<div class="flex min-w-0 flex-col gap-1 pl-8 sm:pl-0">
							<span class="text-base-content/75 text-sm">
								Kein Startort und keine Fahrt. {#if canEdit}<button
										class="link"
										onclick={() => show('startorte')}
									>
										Startort festlegen
									</button>{/if}
							</span>
							{@render names(unknown)}
						</div>
					</article>
				{/if}
				{#each cards as { root, subs } (root.id)}
					<article
						class="border-base-300 grid gap-x-8 gap-y-1 border-b py-3 sm:grid-cols-[17rem_minmax(0,1fr)]"
					>
						{@render place(root.name, 'ph-map-pin', '', total.get(root.id) ?? 0, root.id)}
						<div class="flex min-w-0 flex-col gap-2 pl-8 sm:pl-0">
							{#if here.get(root.id)}{@render names(here.get(root.id)!)}{/if}
							{#each subs as { loc, depth } (loc.id)}
								<div class="flex flex-col gap-0.5" style:padding-left="{(depth - 1) * 0.75}rem">
									<h4 class="text-sm font-semibold">
										<FilterLink kind="o" id={loc.id}>{loc.name}</FilterLink>
										<span class="text-base-content/75 font-normal">{total.get(loc.id)}</span>
									</h4>
									{#if here.get(loc.id)}{@render names(here.get(loc.id)!)}{/if}
								</div>
							{/each}
						</div>
					</article>
				{/each}
				{#if !shown.length}<p class="text-base-content/70 py-4 text-sm">Niemand gefunden.</p>{/if}
			</Fold>

			{#if warningCount || muted.length || lage.slack.noEmails || unreachable.length}
				<Fold id="warnungen" title="Warnungen" count={warningCount}>
					<div class="flex flex-col gap-3 pt-3">
						{#if overdue.length}
							<details class="text-sm" open={overdue.length <= 3}>
								<summary class="text-caution cursor-pointer font-semibold">
									{overdue.length}
									{overdue.length === 1 ? 'Fahrt' : 'Fahrten'} nicht abgehakt
								</summary>
								<ul>
									{#each overdue as w (w.keys[0])}{@render warningRow(w)}{/each}
								</ul>
							</details>
						{/if}
						{#if active.length}
							<ul class="border-base-300 {overdue.length ? 'border-t' : '-mt-3'}">
								{#each allWarnings ? active : active.slice(0, FEW) as w (w.keys[0])}{@render warningRow(
										w
									)}{/each}
							</ul>
							{#if active.length > FEW}
								<button
									class="btn btn-outline btn-sm self-start"
									aria-expanded={allWarnings}
									onclick={() => (allWarnings = !allWarnings)}
								>
									{allWarnings ? 'Weniger zeigen' : `Alle ${active.length} Unstimmigkeiten zeigen`}
								</button>
							{/if}
						{/if}
						{#if lage.slack.noEmails}
							<p class="text-sm">
								Slack liefert keine E-Mail-Adressen, deshalb geht keine Nachricht zu Fahrten raus.
								Slack ist nicht erreichbar oder der App fehlt der Scope <code>
									users:read.email
								</code>.
							</p>
						{:else if unreachable.length}
							<details class="text-sm">
								<summary class="cursor-pointer font-semibold">
									Nicht per Slack erreichbar: {unreachable.length}
								</summary>
								{#each [['no_email', 'Keine E-Mail im Masterplan'], ['not_in_slack', 'E-Mail gehört zu keinem Slack-Konto']] as [reason, title] (reason)}
									{@const ids = unreachable
										.filter((u) => u.reason === reason)
										.map((u) => u.personId)}
									{#if ids.length}
										<div class="mt-2 flex flex-col gap-1">
											<span class="text-base-content/75">{title}</span>{@render names(ids)}
										</div>
									{/if}
								{/each}
							</details>
						{/if}
						{#if doubles.length}
							<details class="text-sm">
								<summary class="cursor-pointer font-semibold">
									Zwei Termine zur gleichen Zeit: {doubles.length}
								</summary>
								<ul>
									{#each doubles as w (w.keys[0])}{@render warningRow(w)}{/each}
								</ul>
							</details>
						{/if}
						{#if muted.length}
							<details class="text-sm">
								<summary class="text-base-content/75 cursor-pointer">
									Stummgeschaltet: {muted.length}
								</summary>
								{#each muted as w (w.key)}
									<div class="flex items-start gap-3 py-1.5">
										<span class="text-base-content/75 flex-1">{w.text}</span>
										{#if canEdit}<button
												class="btn btn-ghost btn-xs"
												onclick={() => mute([w.key], false)}
											>
												Wieder anzeigen
											</button>{/if}
									</div>
								{/each}
							</details>
						{/if}
					</div>
				</Fold>
			{/if}

			<Fold id="fahrten" title="Fahrten" count={listed.length}>
				<div class="flex flex-col gap-3 pt-3">
					{#each [['Unterwegs', moving, moving.length], [nowMinutes == null ? 'Noch nicht abgehakt' : 'Als Nächstes', upcoming, NEXT]] as [title, list, most] (title)}
						{#if (list as ScheduleItem[]).length}
							<h3 class="text-sm font-bold">{title}</h3>
							{#each (list as ScheduleItem[]).slice(0, most as number) as item (item.id)}
								<ShuttleCard
									{item}
									editor={canEdit}
									onChange={load}
									onEdit={canEditSchedule ? () => edit(item) : undefined}
								/>
							{/each}
						{/if}
					{/each}
					{#if listed.length}
						<button class="btn btn-outline btn-sm self-start" onclick={() => show('fahrplan')}>
							{listed.length === 1
								? 'Im Fahrplan ansehen'
								: `Alle ${listed.length} Fahrten im Fahrplan`}
						</button>
					{:else}
						<p class="text-base-content/70 text-sm">
							Keine Fahrten an diesem Tag. Shuttles werden im Ablaufplan angelegt.
						</p>
					{/if}
				</div>
			</Fold>
		{/if}
	{:else}
		<p class="text-base-content/60 text-sm">Noch keine Tage angelegt.</p>
	{/if}
{/if}

{#if (editing || transfer) && lage && day}
	{#key editing?.id ?? transfer}
		<ItemPanel
			item={editing}
			draft={transfer}
			dayId={transfer?.dayId ?? day.id}
			{days}
			dayItems={editingDayItems.length ? editingDayItems : lage.shuttles}
			plan={{
				starts: new Map(lage.starts.map((s) => [s.personId, s.locationId])),
				shuttles: lage.shuttles
			}}
			{people}
			{groups}
			{locations}
			canAddVehicle={canEdit}
			onClose={() => {
				editing = null;
				transfer = null;
				editingDayItems = [];
				navigate({ offen: null });
			}}
			onSaved={load}
		/>
	{/key}
{/if}

{#if showSettings && lage}
	{@const slack = lage.slack}
	<SidePanel
		title="Einstellungen"
		subtitle="Gelten für diese Veranstaltung und werden sofort gespeichert."
		onClose={() => (showSettings = false)}
	>
		<label class="flex flex-col gap-1">
			<span class="text-sm font-bold">Verspätet nach</span>
			<span class="flex items-center gap-2">
				<input
					type="number"
					min="0"
					max="240"
					class="input w-24"
					value={lage.lateMinutes}
					onchange={(e) => setLate((e.target as HTMLInputElement).value)}
				/> Minuten
			</span>
			<span class="text-base-content/70 text-sm">
				Ab dann gibt es eine Warnung, wenn eine Fahrt nicht als losgefahren oder angekommen abgehakt
				ist.
			</span>
		</label>

		<fieldset class="border-base-300 flex flex-col gap-3 border-t pt-5">
			<legend class="sr-only">Slack-Nachrichten zu Fahrten</legend>
			<div class="flex items-center gap-3">
				<img src="/maskottchen/ping-kopf.png" alt="" class="size-12 shrink-0" />
				<div class="flex flex-col gap-1">
					<span class="font-bold" aria-hidden="true">Slack-Nachrichten zu Fahrten</span>
					<p class="text-base-content/70 text-sm">
						Vor jeder Abfahrt bekommen die Eingeteilten von Ping (TMK-Bot) eine Nachricht, in der
						sie Abfahrt und Ankunft bestätigen.
					</p>
				</div>
			</div>
			{#key slackReset}
				{#each [['off', 'Aus', ''], ['test', 'Nur an den Test-Channel', 'Zum Ausprobieren. Die Knöpfe in den Nachrichten ändern trotzdem den echten Masterplan.'], ['live', 'An alle Mitfahrenden', 'Automatisch per Direktnachricht.']] as [id, label, hint] (id)}
					<label
						class="flex cursor-pointer items-start gap-3 {!canSendLive &&
						(id !== 'off' || slack.mode === 'off')
							? 'opacity-50'
							: ''}"
					>
						<input
							type="radio"
							name="slack-mode"
							class="radio radio-sm radio-primary mt-0.5"
							checked={slack.mode === id}
							disabled={!canSendLive && (id !== 'off' || slack.mode === 'off')}
							onchange={() => setSlack(id as ShuttleSlackMode, slack.leadMinutes)}
						/>
						<span class="flex flex-col">
							<span>{label}</span>{#if hint}<span class="text-base-content/70 text-sm">
									{hint}
								</span>{/if}
						</span>
					</label>
				{/each}
			{/key}
			{#if !canSendLive}<p class="text-base-content/70 text-sm">
					Zum Einschalten brauchst du zusätzlich das Recht „echt versenden“.
				</p>{/if}
		</fieldset>

		{#if slack.mode !== 'off'}
			<label class="flex flex-col gap-1">
				<span class="text-sm font-bold">Nachricht kommt</span>
				<span class="flex items-center gap-2">
					<input
						type="number"
						min="0"
						max="240"
						class="input w-24"
						value={slack.leadMinutes}
						disabled={!canSendLive}
						onchange={(e) => setSlack(slack.mode, Number((e.target as HTMLInputElement).value))}
					/> Minuten vor der Abfahrt
				</span>
			</label>
			{#if canSendLive}
				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">
						Orga-Channel für Probleme <span class="text-base-content/70 font-normal">
							(optional)
						</span>
					</span>
					{#key slackReset}
						<input
							class="input w-full"
							placeholder="Channel-ID, z.B. C0123…"
							value={slack.alertChannel ?? ''}
							onchange={(e) => setAlertChannel((e.target as HTMLInputElement).value)}
						/>
					{/key}
					<span class="text-base-content/70 text-sm">
						Meldet Verspätungen, Fehlende und Personen am falschen Ort. Im Testmodus geht alles in
						den Test-Channel.
					</span>
				</label>
			{/if}
			{#if slackTest}
				<div class="flex items-center gap-3 text-sm">
					<button class="btn btn-outline btn-sm" onclick={testAlerts}>Meldungen testen</button>
					{#if alertResult}<span role="status">{alertResult}</span>{/if}
				</div>
			{/if}
		{/if}
	</SidePanel>
{/if}
