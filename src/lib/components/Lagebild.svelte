<!--
	Lagebild: wer gerade wo ist (aus Startorten und Shuttles, siehe $lib/positions), Warnungen, die
	Shuttles des Tages zum Abhaken und die Startorte. Lädt bei jeder Änderung neu (Signal
	vom Server) und einmal pro Minute, weil Verspätungen allein durch die Uhrzeit entstehen.
-->
<script lang="ts">
	import { onMount, tick, untrack } from 'svelte';
	import { fetchDays, fetchItems } from '$lib/api/schedule';
	import { client } from '$lib/api/rumbleClient/client';
	import { act } from '$lib/api/call';
	import { ancestry, indexLocations, locationTree } from '$lib/locations';
	import { plannedEnd, plannedPosition, type Position, type Warning, type WarningPart } from '$lib/positions';
	import type { ShuttleSlackMode } from '$lib/shuttleSlack';
	import { parseMinutes, toISODate } from '$lib/utils/dates';
	import type { Group, Location, Person, ScheduleDay, ScheduleItem } from '$lib/types';
	import { leavePanel } from '$lib/utils/panel';
	import { navigate, param, useDay, useOpen } from '$lib/utils/url.svelte';
	import DayTabs from './DayTabs.svelte';
	import DayStarts from './DayStarts.svelte';
	import ShuttleCard from './ShuttleCard.svelte';
	import DayMovements from './DayMovements.svelte';
	import ItemPanel from './ItemPanel.svelte';
	import PageHead from './PageHead.svelte';
	import Segmented from './Segmented.svelte';
	import SidePanel from './SidePanel.svelte';
	import TimeScrubber from './TimeScrubber.svelte';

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
	let groupId = $state<number | null>(null);
	// Ansicht samt Unteransicht des Tagesverlaufs in einem Parameter; ohne = „Jetzt“
	const TABS = { plan: 'fahrplan', load: 'belegung', routes: 'wege' } as const;
	type Tab = keyof typeof TABS;
	const openTab = $derived((Object.keys(TABS) as Tab[]).find((t) => TABS[t] === param('ansicht')));
	const dayTab = $derived<Tab>(openTab ?? 'plan');
	const mode = $derived<'now' | 'day' | 'starts'>(param('ansicht') === 'startorte' ? 'starts' : openTab ? 'day' : 'now');
	let showSettings = $state(false);
	function selectDay(id: number | null) {
		if (id !== dayId && leavePanel()) navigate({ tag: id });
	}
	// Fahrt oder Programmpunkt im Seitenpanel bearbeiten; `all` = alle Punkte des Tages für die Hinweise.
	function edit(item: ScheduleItem, all: ScheduleItem[] = []) {
		if (!leavePanel()) return;
		editingDayItems = all;
		editing = item;
		navigate({ offen: item.id });
	}
	// Zeitleiste in „Wer ist wo“: gewählte Uhrzeit in Minuten (laut Plan), null = live
	let scrub = $state<number | null>(null);
	let editing = $state<ScheduleItem | null>(null);
	let editingDayItems = $state<ScheduleItem[]>([]);
	// Tagesverlauf von außen steuern (Links in den Warnungen)
	let daySearch = $state('');
	let openTrip = $state<number | null>(null);

	// Programmpunkt in einer Warnung: mit schedule.edit der Dialog; bei Verspätung (oder ohne Recht)
	// die Fahrt im Tagesverlauf aufgeklappt, dort wird abgehakt.
	const LATE = ['late_departure', 'late_arrival'];
	const shuttle = (itemId: number) => lage?.shuttles.find((s) => s.id === itemId) ?? null;
	const editsItem = (w: Warning) => canEditSchedule && !LATE.includes(w.kind);
	const linkable = (w: Warning, part: WarningPart) =>
		typeof part !== 'string' && ('personId' in part || editsItem(w) || shuttle(part.itemId) != null);
	async function follow(w: Warning, part: WarningPart) {
		if (typeof part === 'string' || !day) return;
		if ('personId' in part) {
			navigate({ ansicht: TABS.routes });
			daySearch = part.text;
			return;
		}
		if (editsItem(w)) {
			const all = await fetchItems(day.id, locations);
			const item = all.find((i) => i.id === part.itemId);
			if (item) {
				edit(item, all);
				return;
			}
		}
		if (!shuttle(part.itemId)) return;
		openTrip = part.itemId;
		await navigate({ ansicht: TABS.plan });
		await tick();
		document.getElementById(`trip-${part.itemId}`)?.scrollIntoView({ block: 'center', behavior: 'smooth' });
	}

	// Die Seite baut das Lagebild je Veranstaltung neu auf, `eventId` ändert sich hier also nicht.
	onMount(async () => {
		if (eventId) days = await fetchDays(eventId);
	});
	// Aus einem Link: auch Punkte, die keine Fahrt sind (aus den Warnungen geöffnet).
	let linked = $state.raw<ScheduleItem[]>([]);
	$effect(() => {
		const id = canEditSchedule && param('offen') ? dayId : null;
		if (id) fetchItems(id, untrack(() => locations)).then((rows) => (linked = rows));
	});
	useOpen(() => linked.filter((i) => i.dayId === dayId), () => editing?.id, (item) => edit(item, linked));

	async function load() {
		const id = dayId;
		if (!id) return;
		const now = new Date();
		const data = (await client.query.lagebild({
			__args: { dayId: id, today: toISODate(now), minutes: now.getHours() * 60 + now.getMinutes() }
		} as never)) as unknown as Lage;
		if (id !== dayId) return;
		const at = (v: Date | string | null) => (v ? new Date(v) : null);
		lage = { ...data, shuttles: data.shuttles.map((i) => ({ ...i, departedAt: at(i.departedAt), arrivedAt: at(i.arrivedAt) })) };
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
	const inFilter = $derived.by(() => {
		const g = groups.find((x) => x.id === groupId);
		return (personId: number | null) => !g || personId == null || g.personIds.includes(personId);
	});
	const positions = $derived((lage?.positions ?? []).filter((p) => inFilter(p.personId)));
	const nowMinutes = $derived(loadedAt && day?.date === toISODate(loadedAt) ? loadedAt.getHours() * 60 + loadedAt.getMinutes() : null);
	// Fahrten mit Uhrzeit, für die Zeitleiste
	const trips = $derived(
		(lage?.shuttles ?? [])
			.filter((s) => s.personIds.some(inFilter))
			.flatMap((s) => {
				const from = parseMinutes(s.time);
				return from == null ? [] : [{ from, to: plannedEnd(s) ?? from }];
			})
	);
	// Was die Karten zeigen: live oder laut Plan zur gewählten Uhrzeit.
	const shown = $derived.by(() => {
		const at = scrub;
		if (at == null || !lage) return positions;
		const { starts, shuttles } = lage;
		const startOf = new Map(starts.map((s) => [s.personId, s.locationId]));
		return positions.map(({ personId }) => ({ personId, ...plannedPosition(startOf.get(personId) ?? null, shuttles, personId, at) }));
	});

	// Personen je Ort, und Zählung inklusive aller Unterorte.
	const here = $derived.by(() => {
		const map = new Map<number, number[]>();
		for (const p of shown) if (p.kind === 'at') map.set(p.locationId, [...(map.get(p.locationId) ?? []), p.personId]);
		return map;
	});
	const total = $derived.by(() => {
		const map = new Map<number, number>();
		for (const [loc, ids] of here) for (const a of ancestry(loc, index)) map.set(a.id, (map.get(a.id) ?? 0) + ids.length);
		return map;
	});
	const transit = $derived.by(() => {
		const map = new Map<number, number[]>();
		for (const p of shown) if (p.kind === 'transit') map.set(p.itemId, [...(map.get(p.itemId) ?? []), p.personId]);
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
	const atCount = $derived(positions.filter((p) => p.kind === 'at').length);
	const transitCount = $derived(positions.filter((p) => p.kind === 'transit').length);
	const byTime = (a: ScheduleItem, b: ScheduleItem) => (a.time ?? '99').localeCompare(b.time ?? '99') || a.sortOrder - b.sortOrder;
	const moving = $derived((lage?.shuttles ?? []).filter((s) => s.departedAt && !s.arrivedAt).sort(byTime));
	const upcoming = $derived((lage?.shuttles ?? []).filter((s) => !s.departedAt).sort(byTime));
	const done = $derived((lage?.shuttles ?? []).filter((s) => s.arrivedAt).sort(byTime));
	const unknown = $derived(shown.filter((p) => p.kind === 'unknown').map((p) => p.personId));
	const warnings = $derived((lage?.warnings ?? []).filter((w) => (w.personIds ? w.personIds.some(inFilter) : inFilter(w.personId))));
	const active = $derived(warnings.filter((w) => !w.muted && w.kind !== 'double_booked'));
	const doubles = $derived(warnings.filter((w) => !w.muted && w.kind === 'double_booked'));
	const muted = $derived(warnings.filter((w) => w.muted));

	async function mute(key: string, on: boolean) {
		if (eventId && (await act(() => client.mutate.muteWarning({ __args: { eventId: eventId!, key, muted: on } })))) load();
	}
	async function setLate(value: string) {
		const minutes = Number(value);
		if (eventId && (await act(() => client.mutate.setShuttleLateMinutes({ __args: { eventId: eventId!, minutes } })))) load();
	}
	async function setSlack(next: ShuttleSlackMode, leadMinutes: number) {
		if (!eventId) return;
		if (next === 'live' && lage?.slack.mode !== 'live' && !confirm('Ab jetzt bekommen alle Mitfahrenden vor jeder Fahrt automatisch eine Slack-Nachricht. Einschalten?')) return void slackReset++;
		await act(() => client.mutate.setShuttleSlack({ __args: { eventId: eventId!, mode: next, leadMinutes } }));
		// Auch nach einem Fehler: die Auswahl soll den echten Stand zeigen.
		await load();
		slackReset++;
	}
	// Hochzählen setzt die Felder auf den gespeicherten Stand zurück (z.B. nach einer Ablehnung), ohne dass
	// ein Live-Update eine laufende Eingabe löscht.
	let slackReset = $state(0);
	async function setAlertChannel(channel: string) {
		if (eventId) await act(() => client.mutate.setShuttleAlertChannel({ __args: { eventId: eventId!, channel } }));
		await load();
		slackReset++;
	}
	let alertResult = $state('');
	async function testAlerts() {
		alertResult = '…';
		const sent = await act(async () => {
			const n = (await client.mutate.sendShuttleAlertTest({ __args: { dayId: dayId! } })) as unknown as number;
			alertResult = n ? `${n} gesendet` : 'Für diesen Tag gibt es nichts zu melden';
		});
		if (!sent) alertResult = '';
	}
	const slackTest = $derived(canEdit && canSendTest && lage?.slack.mode === 'test');
	const unreachable = $derived((lage?.slack.unreachable ?? []).filter((u) => inFilter(u.personId)));
	const clock = (d: Date) => d.toLocaleTimeString('de-DE', { hour: '2-digit', minute: '2-digit' });
</script>

{#snippet warningRow(w: Warning)}
	<div class="bg-warning/10 flex items-start gap-3 px-4 py-2.5 text-sm">
		<i class="fa-solid fa-triangle-exclamation text-caution mt-0.5" aria-hidden="true"></i>
		<span class="flex-1">
			{#each w.parts ?? [w.text] as part, pi (pi)}
				{#if typeof part === 'string'}{part}{:else if linkable(w, part)}<button
						type="button"
						class="link link-hover font-semibold"
						title={'personId' in part ? 'Tagesverlauf dieser Person' : editsItem(w) ? 'Bearbeiten' : 'Fahrt öffnen'}
						onclick={() => follow(w, part)}>{part.text}</button
					>{:else}{part.text}{/if}
			{/each}
		</span>
		{#if canEdit}
			<button class="btn btn-ghost btn-xs" onclick={() => mute(w.key, true)} title="Diese Warnung stummschalten">
				<i class="fa-solid fa-bell-slash"></i> Stumm
			</button>
		{/if}
	</div>
{/snippet}

{#snippet figure(label: string, value: number, alarm = false)}
	<div class="flex items-baseline gap-2">
		<dd class="order-first text-2xl font-light tabular-nums {alarm && value ? 'text-caution font-bold' : ''}">{value}</dd>
		<dt class="text-sm">{label}</dt>
	</div>
{/snippet}

{#snippet chips(ids: number[])}
	{@const sorted = [...ids].sort((a, b) => (nameOf.get(a) ?? '').localeCompare(nameOf.get(b) ?? '', 'de'))}
	{#snippet list()}
		<div class="flex flex-wrap gap-1">
			{#each sorted as id (id)}<span class="badge badge-sm bg-base-100">{nameOf.get(id) ?? `#${id}`}</span>{/each}
		</div>
	{/snippet}
	{#if sorted.length <= 24}
		{@render list()}
	{:else}
		<details>
			<summary class="cursor-pointer text-sm opacity-70">{sorted.length} Namen anzeigen</summary>
			<div class="mt-2">{@render list()}</div>
		</details>
	{/if}
{/snippet}

<PageHead title="Lagebild" text="Wer gerade wo ist, berechnet aus Startorten und Shuttles.">
	{#if loadedAt}
		<span class="text-base-content/70 text-sm" title={live ? 'Änderungen erscheinen sofort' : 'Keine Live-Verbindung, aktualisiert sich einmal pro Minute'}>
			{#if live}<i class="fa-solid fa-circle text-success mr-1 align-middle text-[0.5rem]" aria-hidden="true"></i>{/if}{live ? 'Live, Stand' : 'Stand'} {clock(loadedAt)}
		</span>
		<button class="btn btn-ghost btn-sm btn-square" onclick={load} aria-label="Aktualisieren" title="Aktualisieren"><i class="fa-solid fa-rotate" aria-hidden="true"></i></button>
	{/if}
	{#if canEdit && lage}
		<button class="btn btn-outline btn-sm" onclick={() => leavePanel() && (showSettings = true)}>
			<i class="fa-solid fa-gear" aria-hidden="true"></i> Einstellungen
			{#if lage.slack.mode !== 'off'}<span class="badge badge-sm {lage.slack.mode === 'live' ? 'badge-success' : 'badge-ghost'}">Slack {lage.slack.mode === 'live' ? 'an' : 'Test'}</span>{/if}
		</button>
	{/if}
</PageHead>

{#if !eventId}
	<p class="text-base-content/70 text-sm">Wähle zuerst links eine Veranstaltung.</p>
{:else}
	<DayTabs {days} bind:selectedId={() => dayId, selectDay} />
	{#if day}
		<div class="flex flex-wrap items-center gap-3">
			<Segmented
				label="Ansicht"
				value={mode}
				onchange={(v) => navigate({ ansicht: v === 'now' ? null : v === 'starts' ? 'startorte' : TABS.plan })}
				options={[
					{ id: 'now', label: 'Jetzt' },
					{ id: 'day', label: 'Tagesverlauf' },
					{ id: 'starts', label: 'Startorte' }
				]}
			/>
			<select class="select select-sm w-48" bind:value={groupId} aria-label="Nach Gruppe filtern" disabled={mode === 'starts'}>
				<option value={null}>Alle Personen</option>
				{#each groups as g (g.id)}<option value={g.id}>{g.name}</option>{/each}
			</select>
		</div>

		{#if !lage}
			<span class="loading loading-spinner loading-sm"></span>
		{:else if mode === 'starts'}
			{#key day.id}
				<DayStarts {day} {days} {people} {groups} {locations} {canEdit} onChange={load} planned={new Map(lage.starts.map((x) => [x.personId, x.locationId]))} />
			{/key}
		{:else if mode === 'day'}
			<DayMovements
				shuttles={lage.shuttles}
				starts={lage.starts}
				{people}
				{locations}
				filter={inFilter}
				{canEdit}
				{slackTest}
				onChange={load}
				onEditItem={canEditSchedule ? (item) => edit(item) : undefined}
				bind:tab={() => dayTab, (t) => navigate({ ansicht: TABS[t] })}
				bind:search={daySearch}
				bind:openTrip
				now={nowMinutes}
			/>
		{:else}
			<dl class="bg-base-200 grid grid-cols-2 gap-x-8 gap-y-1 px-4 py-3 sm:flex sm:flex-wrap" aria-label="Kennzahlen">
				{@render figure('vor Ort', atCount)}
				{@render figure('unterwegs', transitCount)}
				{@render figure('nicht erfasst', positions.filter((p) => p.kind === 'unknown').length)}
				{@render figure(active.length === 1 ? 'Warnung' : 'Warnungen', active.length, true)}
			</dl>

			{#if lage.slack.noEmails}
				<p class="bg-warning/10 px-4 py-2.5 text-sm">
					Slack liefert keine E-Mail-Adressen, deshalb geht keine Nachricht zu Fahrten raus. Slack ist nicht erreichbar oder der App fehlt der Scope <code>users:read.email</code>.
				</p>
			{:else if unreachable.length}
				<details class="bg-warning/10 px-4 py-2.5 text-sm">
					<summary class="cursor-pointer">Nicht per Slack erreichbar: {unreachable.length} Mitfahrende dieses Tages</summary>
					{#each [['no_email', 'Keine E-Mail im Masterplan'], ['not_in_slack', 'E-Mail gehört zu keinem Slack-Konto']] as [reason, title] (reason)}
						{@const ids = unreachable.filter((u) => u.reason === reason).map((u) => u.personId)}
						{#if ids.length}
							<div class="mt-2 flex flex-col gap-1"><span class="font-semibold">{title}</span>{@render chips(ids)}</div>
						{/if}
					{/each}
				</details>
			{/if}

			{#if active.length || doubles.length || muted.length}
				<section class="flex flex-col gap-2" aria-label="Warnungen">
					<h2 class="section-title">Warnungen</h2>
					{#each active as w (w.key)}{@render warningRow(w)}{/each}
					{#if doubles.length}
						<details class="text-sm">
							<summary class="cursor-pointer font-semibold">Doppelbelegungen ({doubles.length}) <span class="text-base-content/60 font-normal">– zwei Termine zur gleichen Zeit</span></summary>
							<div class="mt-2 flex flex-col gap-2">{#each doubles as w (w.key)}{@render warningRow(w)}{/each}</div>
						</details>
					{/if}
					{#if muted.length}
						<details class="text-sm">
							<summary class="text-base-content/60 cursor-pointer">Stumm ({muted.length})</summary>
							{#each muted as w (w.key)}
								<div class="flex items-start gap-3 px-4 py-1 opacity-70">
									<span class="flex-1">{w.text}</span>
									{#if canEdit}<button class="btn btn-ghost btn-xs" onclick={() => mute(w.key, false)}>Wieder anzeigen</button>{/if}
								</div>
							{/each}
						</details>
					{/if}
				</section>
			{/if}

			<!-- Auf dem Handy zuerst das, was man abhakt; auf breiten Bildschirmen stehen die Shuttles rechts. -->
			<div class="grid gap-x-10 gap-y-8 2xl:grid-cols-[minmax(0,3fr)_minmax(0,2fr)]">
			<section class="flex min-w-0 flex-col gap-3" aria-label="Shuttles">
				<h2 class="section-title">Shuttles</h2>
				{#if !lage.shuttles.length}
					<p class="text-base-content/60 text-sm">Keine Shuttles an diesem Tag. Shuttles werden im Ablaufplan angelegt.</p>
				{/if}
				{#each [['Unterwegs', moving], ['Als Nächstes', upcoming]] as [title, list] (title)}
					{#if (list as ScheduleItem[]).length}
						<h3 class="text-sm font-bold">{title} <span class="text-base-content/70 font-normal">{(list as ScheduleItem[]).length}</span></h3>
						<div class="grid gap-3 lg:grid-cols-2 2xl:grid-cols-1">
							{#each list as ScheduleItem[] as item (item.id)}
								<ShuttleCard {item} editor={canEdit} onChange={load} {slackTest} onEdit={canEditSchedule ? () => edit(item) : undefined} />
							{/each}
						</div>
					{/if}
				{/each}
				{#if done.length}
					<details>
						<summary class="cursor-pointer text-sm font-bold">Erledigt <span class="text-base-content/70 font-normal">{done.length}</span></summary>
						<div class="mt-3 grid gap-3 lg:grid-cols-2 2xl:grid-cols-1">
							{#each done as item (item.id)}
								<ShuttleCard {item} editor={canEdit} onChange={load} {slackTest} onEdit={canEditSchedule ? () => edit(item) : undefined} />
							{/each}
						</div>
					</details>
				{/if}
			</section>

			<section class="flex min-w-0 flex-col gap-3 2xl:order-first" aria-label="Wer ist wo">
				<h2 class="section-title">Wer ist wo</h2>
				<TimeScrubber bind:value={scrub} {trips} now={nowMinutes} />
				<div class="grid gap-3 sm:grid-cols-2">
					{#each [...transit] as [itemId, ids] (itemId)}
						{@const sh = lage.shuttles.find((s) => s.id === itemId)}
						<article class="bg-warning/10 flex flex-col gap-3 p-4">
							<div class="flex items-start justify-between gap-3">
								<div class="flex flex-col">
									<span class="text-caution text-sm font-bold">
										<i class="fa-solid fa-van-shuttle mr-1" aria-hidden="true"></i>Unterwegs{#if scrub != null}{#if sh?.endTime}{` bis ${sh.endTime}`}{/if}{:else if sh?.departedAt}{` seit ${clock(sh.departedAt)}`}{/if}
									</span>
									<span class="font-semibold">{sh?.locationLabel ?? 'Shuttle'}</span>
								</div>
								<span class="text-3xl leading-none font-light tabular-nums">{ids.length}</span>
							</div>
							{@render chips(ids)}
						</article>
					{/each}
					{#each cards as { root, subs } (root.id)}
						<article class="bg-base-200 flex flex-col gap-3 p-4">
							<div class="flex items-start justify-between gap-3">
								<span class="text-lg font-semibold"><i class="fa-solid fa-location-dot text-primary mr-1.5" aria-hidden="true"></i>{root.name}</span>
								<span class="text-3xl leading-none font-light tabular-nums">{total.get(root.id)}</span>
							</div>
							{#if here.get(root.id)}{@render chips(here.get(root.id)!)}{/if}
							{#each subs as { loc, depth } (loc.id)}
								<div class="border-base-300 flex flex-col gap-1.5 border-l-2 pl-3" style:margin-left="{(depth - 1) * 0.75}rem">
									<div class="flex items-center justify-between gap-2 text-sm">
										<span class="font-semibold">{loc.name}</span>
										<span class="badge badge-sm">{total.get(loc.id)}</span>
									</div>
									{#if here.get(loc.id)}{@render chips(here.get(loc.id)!)}{/if}
								</div>
							{/each}
						</article>
					{/each}
					{#if unknown.length}
						<article class="border-base-300 flex flex-col gap-3 border-2 border-dashed p-4">
							<div class="flex items-start justify-between gap-3">
								<div class="flex flex-col">
									<span class="font-semibold"><i class="fa-solid fa-circle-question mr-1.5 opacity-50" aria-hidden="true"></i>Nicht erfasst</span>
									<span class="text-xs opacity-60">kein Startort und kein Shuttle</span>
								</div>
								<span class="text-3xl leading-none font-light opacity-60">{unknown.length}</span>
							</div>
							{@render chips(unknown)}
						</article>
					{/if}
				</div>
				{#if !cards.length && !transit.size && !unknown.length}
					<p class="text-base-content/60 text-sm">Noch niemand erfasst.</p>
				{/if}
			</section>
			</div>
		{/if}
	{:else}
		<p class="text-base-content/60 text-sm">Noch keine Tage angelegt.</p>
	{/if}
{/if}

{#if editing && lage && day}
	{#key editing.id}
	<ItemPanel
		item={editing}
		dayId={day.id}
		{days}
		dayItems={editingDayItems.length ? editingDayItems : lage.shuttles}
		plan={{ starts: new Map(lage.starts.map((s) => [s.personId, s.locationId])), shuttles: lage.shuttles }}
		{people}
		{groups}
		{locations}
		onClose={() => {
			editing = null;
			editingDayItems = [];
			navigate({ offen: null });
		}}
		onSaved={load}
	/>
	{/key}
{/if}

{#if showSettings && lage}
	{@const slack = lage.slack}
	<SidePanel title="Einstellungen" subtitle="Gelten für diese Veranstaltung und werden sofort gespeichert." onClose={() => (showSettings = false)}>
		<label class="flex flex-col gap-1">
			<span class="text-sm font-bold">Verspätet nach</span>
			<span class="flex items-center gap-2">
				<input type="number" min="0" max="240" class="input w-24" value={lage.lateMinutes} onchange={(e) => setLate((e.target as HTMLInputElement).value)} /> Minuten
			</span>
			<span class="text-base-content/70 text-sm">Ab dann gibt es eine Warnung, wenn eine Fahrt nicht als losgefahren oder angekommen abgehakt ist.</span>
		</label>

		<fieldset class="border-base-300 flex flex-col gap-3 border-t pt-5">
			<legend class="sr-only">Slack-Nachrichten zu Fahrten</legend>
			<span class="font-bold" aria-hidden="true">Slack-Nachrichten zu Fahrten</span>
			<p class="text-base-content/70 text-sm">Vor jeder Abfahrt bekommen die Eingeteilten eine Nachricht, in der sie Abfahrt und Ankunft bestätigen.</p>
			{#key slackReset}
				{#each [['off', 'Aus', ''], ['test', 'Nur an den Test-Channel', 'Zum Ausprobieren. Die Knöpfe in den Nachrichten ändern trotzdem den echten Masterplan.'], ['live', 'An alle Mitfahrenden', 'Automatisch per Direktnachricht.']] as [id, label, hint] (id)}
					<label class="flex cursor-pointer items-start gap-3 {!canSendLive && (id !== 'off' || slack.mode === 'off') ? 'opacity-50' : ''}">
						<input
							type="radio"
							name="slack-mode"
							class="radio radio-sm radio-primary mt-0.5"
							checked={slack.mode === id}
							disabled={!canSendLive && (id !== 'off' || slack.mode === 'off')}
							onchange={() => setSlack(id as ShuttleSlackMode, slack.leadMinutes)}
						/>
						<span class="flex flex-col"><span>{label}</span>{#if hint}<span class="text-base-content/70 text-sm">{hint}</span>{/if}</span>
					</label>
				{/each}
			{/key}
			{#if !canSendLive}<p class="text-base-content/70 text-sm">Zum Einschalten brauchst du zusätzlich das Recht „echt versenden“.</p>{/if}
		</fieldset>

		{#if slack.mode !== 'off'}
			<label class="flex flex-col gap-1">
				<span class="text-sm font-bold">Nachricht kommt</span>
				<span class="flex items-center gap-2">
					<input type="number" min="0" max="240" class="input w-24" value={slack.leadMinutes} disabled={!canSendLive} onchange={(e) => setSlack(slack.mode, Number((e.target as HTMLInputElement).value))} /> Minuten vor der Abfahrt
				</span>
			</label>
			{#if canSendLive}
				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">Orga-Channel für Probleme <span class="text-base-content/70 font-normal">(optional)</span></span>
					{#key slackReset}
						<input class="input w-full" placeholder="Channel-ID, z.B. C0123…" value={slack.alertChannel ?? ''} onchange={(e) => setAlertChannel((e.target as HTMLInputElement).value)} />
					{/key}
					<span class="text-base-content/70 text-sm">Meldet Verspätungen, Fehlende und Personen am falschen Ort. Im Testmodus geht alles in den Test-Channel.</span>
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
