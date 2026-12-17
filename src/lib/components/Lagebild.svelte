<!--
	Lagebild: wer gerade wo ist (aus Startorten und Shuttles, siehe $lib/positions), Warnungen, die
	Shuttles des Tages zum Abhaken und die Startorte. Lädt bei jeder Änderung neu (Signal
	vom Server) und einmal pro Minute, weil Verspätungen allein durch die Uhrzeit entstehen.
-->
<script lang="ts">
	import { tick } from 'svelte';
	import { fetchDays, fetchItems } from '$lib/api/schedule';
	import { client } from '$lib/api/rumbleClient/client';
	import { act } from '$lib/api/call';
	import { ancestry, indexLocations, locationTree } from '$lib/locations';
	import { plannedEnd, plannedPosition, type Position, type Warning, type WarningPart } from '$lib/positions';
	import type { ShuttleSlackMode } from '$lib/shuttleSlack';
	import { parseMinutes, pickInitialDay, toISODate } from '$lib/utils/dates';
	import type { Group, Location, Person, ScheduleDay, ScheduleItem } from '$lib/types';
	import DayTabs from './DayTabs.svelte';
	import DayStarts from './DayStarts.svelte';
	import ShuttleCard from './ShuttleCard.svelte';
	import DayMovements from './DayMovements.svelte';
	import ItemModal from './ItemModal.svelte';
	import TimeScrubber from './TimeScrubber.svelte';

	let {
		people,
		locations,
		groups,
		eventId,
		canEdit,
		canEditSchedule = false,
		canSendLive = false,
		canSendTest = false
	}: {
		people: Person[];
		locations: Location[];
		groups: Group[];
		eventId: number | null;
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
	let dayId = $state<number | null>(null);
	const day = $derived(days.find((d) => d.id === dayId) ?? null);
	let lage = $state<Lage | null>(null);
	let loadedAt = $state<Date | null>(null);
	let groupId = $state<number | null>(null);
	let mode = $state<'now' | 'day'>('now');
	// Zeitleiste in „Wer ist wo“: gewählte Uhrzeit in Minuten (laut Plan), null = live
	let scrub = $state<number | null>(null);
	let editing = $state<ScheduleItem | null>(null);
	let editingDayItems = $state<ScheduleItem[]>([]);
	// Tagesverlauf von außen steuern (Links in den Warnungen)
	let dayTab = $state<'plan' | 'load' | 'routes'>('plan');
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
			mode = 'day';
			dayTab = 'routes';
			daySearch = part.text;
			return;
		}
		if (editsItem(w)) {
			const all = await fetchItems(day.id, locations);
			const item = all.find((i) => i.id === part.itemId);
			if (item) {
				editingDayItems = all;
				editing = item;
				return;
			}
		}
		if (!shuttle(part.itemId)) return;
		mode = 'day';
		dayTab = 'plan';
		openTrip = part.itemId;
		await tick();
		document.getElementById(`trip-${part.itemId}`)?.scrollIntoView({ block: 'center', behavior: 'smooth' });
	}

	$effect(() => {
		if (!eventId) return;
		fetchDays(eventId).then((d) => {
			days = d;
			dayId = pickInitialDay(d)?.id ?? null;
		});
	});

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

	// EventSource verbindet sich nach einem Abbruch selbst neu; `open` holt nach, was dazwischen war.
	let live = $state(false);
	$effect(() => {
		if (!eventId) return;
		const url = new URL('/api/graphql', location.origin);
		url.searchParams.set('query', 'subscription ($e: Int!) { lagebildChanged(eventId: $e) }');
		url.searchParams.set('variables', JSON.stringify({ e: eventId }));
		const source = new EventSource(url);
		let pending: ReturnType<typeof setTimeout> | undefined;
		// Mehrere Änderungen kurz nacheinander: einmal laden.
		const soon = () => {
			clearTimeout(pending);
			pending = setTimeout(load, 250);
		};
		source.addEventListener('open', () => {
			live = true;
			soon();
		});
		source.addEventListener('next', soon);
		source.addEventListener('error', () => (live = false));
		return () => {
			clearTimeout(pending);
			source.close();
			live = false;
		};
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
	const warnings = $derived((lage?.warnings ?? []).filter((w) => inFilter(w.personId)));
	const active = $derived(warnings.filter((w) => !w.muted));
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

{#snippet figure(label: string, value: number, tone: string)}
	<div class="bg-base-100 flex flex-col gap-1 px-5 py-4">
		<span class="text-xs font-bold tracking-widest uppercase opacity-70">{label}</span>
		<span class="text-3xl font-light {tone}">{value}</span>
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

{#if !eventId}
	<p class="text-base-content/60 text-sm">Erst eine Veranstaltung auswählen.</p>
{:else}
	<DayTabs {days} bind:selectedId={dayId} />
	{#if day}
		<div class="flex flex-wrap items-center gap-3 text-sm">
			<div class="join" role="group" aria-label="Ansicht">
				<button class="btn btn-sm join-item {mode === 'now' ? 'btn-primary' : ''}" aria-pressed={mode === 'now'} onclick={() => (mode = 'now')}>Jetzt</button>
				<button class="btn btn-sm join-item {mode === 'day' ? 'btn-primary' : ''}" aria-pressed={mode === 'day'} onclick={() => (mode = 'day')}>Tagesverlauf</button>
			</div>
			<select class="select select-bordered select-sm" bind:value={groupId} aria-label="Nach Gruppe filtern">
				<option value={null}>Alle Personen</option>
				{#each groups as g (g.id)}<option value={g.id}>{g.name}</option>{/each}
			</select>
			{#if loadedAt}<span class="text-base-content/60" title={live ? 'Änderungen erscheinen sofort' : 'Keine Live-Verbindung, aktualisiert sich einmal pro Minute'}>{#if live}<i class="fa-solid fa-circle text-success mr-1 text-[0.5rem]" aria-hidden="true"></i>{/if}{live ? 'Live · ' : ''}Stand {clock(loadedAt)}</span>{/if}
			<button class="btn btn-ghost btn-sm" onclick={load} aria-label="Aktualisieren"><i class="fa-solid fa-rotate"></i></button>
			{#if canEdit && lage}
				{@const slack = lage.slack}
				<div class="ml-auto flex flex-wrap items-center gap-2">
					<label class="flex items-center gap-2">
						<span><i class="fa-brands fa-slack" aria-hidden="true"></i> Slack zu Fahrten</span>
						{#key slackReset}
							<select
								class="select select-bordered select-sm w-auto"
								value={slack.mode}
								disabled={!canSendLive && slack.mode === 'off'}
								title={canSendLive ? undefined : 'Einschalten braucht zusätzlich das Recht „echt versenden“'}
								onchange={(e) => setSlack((e.target as HTMLSelectElement).value as ShuttleSlackMode, slack.leadMinutes)}
							>
								<option value="off">aus</option>
								<option value="test" disabled={!canSendLive}>nur Test-Channel</option>
								<option value="live" disabled={!canSendLive}>an alle Mitfahrenden</option>
							</select>
						{/key}
					</label>
					{#if slack.mode !== 'off'}
						<label class="flex items-center gap-2">
							<input
								type="number"
								min="0"
								max="240"
								class="input input-bordered input-sm w-20"
								value={slack.leadMinutes}
								disabled={!canSendLive}
								onchange={(e) => setSlack(slack.mode, Number((e.target as HTMLInputElement).value))}
							/>
							Minuten vorher
						</label>
						{#if canSendLive}
							<label class="flex items-center gap-2" title="Verspätet, fehlt oder am falschen Ort. Im Testmodus gehen die Meldungen immer in den Test-Channel.">
								Orga-Channel
								{#key slackReset}
									<input
										class="input input-bordered input-sm w-36"
										placeholder="ID, z. B. C0123…"
										value={slack.alertChannel ?? ''}
										onchange={(e) => setAlertChannel((e.target as HTMLInputElement).value)}
									/>
								{/key}
							</label>
						{/if}
						{#if slackTest}
							<button class="btn btn-outline btn-sm" onclick={testAlerts}>Meldungen testen</button>
							{#if alertResult}<span role="status">{alertResult}</span>{/if}
						{/if}
					{/if}
				</div>
				<label class="flex items-center gap-2">
					Verspätet nach
					<input
						type="number"
						min="0"
						max="240"
						class="input input-bordered input-sm w-20"
						value={lage.lateMinutes}
						onchange={(e) => setLate((e.target as HTMLInputElement).value)}
					/>
					Minuten
				</label>
			{/if}
		</div>

		{#if !lage}
			<span class="loading loading-spinner loading-sm"></span>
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
				onEditItem={canEditSchedule ? (item) => (editing = item) : undefined}
				bind:tab={dayTab}
				bind:search={daySearch}
				bind:openTrip
				now={nowMinutes}
			/>
		{:else}
			<div class="bg-base-300 grid grid-cols-2 gap-px sm:grid-cols-4" aria-label="Kennzahlen">
				{@render figure('Vor Ort', atCount, '')}
				{@render figure('Unterwegs', transitCount, transitCount ? 'text-warning' : '')}
				{@render figure('Nicht erfasst', positions.filter((p) => p.kind === 'unknown').length, '')}
				{@render figure('Warnungen', active.length, active.length ? 'text-warning' : '')}
			</div>

			{#if lage.slack.noEmails}
				<p class="bg-warning/10 border-warning border-l-4 px-4 py-2.5 text-sm">
					Slack liefert keine E-Mail-Adressen, deshalb geht keine Nachricht zu Fahrten raus. Slack ist nicht erreichbar oder der App fehlt der Scope <code>users:read.email</code>.
				</p>
			{:else if unreachable.length}
				<details class="bg-warning/10 border-warning border-l-4 px-4 py-2.5 text-sm">
					<summary class="cursor-pointer">Nicht per Slack erreichbar: {unreachable.length} Mitfahrende dieses Tages</summary>
					{#each [['no_email', 'Keine E-Mail im Masterplan'], ['not_in_slack', 'E-Mail gehört zu keinem Slack-Konto']] as [reason, title] (reason)}
						{@const ids = unreachable.filter((u) => u.reason === reason).map((u) => u.personId)}
						{#if ids.length}
							<div class="mt-2 flex flex-col gap-1"><span class="font-semibold">{title}</span>{@render chips(ids)}</div>
						{/if}
					{/each}
				</details>
			{/if}

			{#if active.length || muted.length}
				<section class="flex flex-col gap-2" aria-label="Warnungen">
					<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">Warnungen</h2>
					{#each active as w (w.key)}
						<div class="bg-warning/10 border-warning flex items-start gap-3 border-l-4 px-4 py-2.5 text-sm">
							<i class="fa-solid fa-triangle-exclamation text-warning mt-0.5" aria-hidden="true"></i>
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
					{/each}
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

			<section class="flex flex-col gap-3" aria-label="Wer ist wo">
				<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">Wer ist wo</h2>
				<TimeScrubber bind:value={scrub} {trips} now={nowMinutes} />
				<div class="grid gap-3 sm:grid-cols-2 xl:grid-cols-3">
					{#each [...transit] as [itemId, ids] (itemId)}
						{@const sh = lage.shuttles.find((s) => s.id === itemId)}
						<article class="bg-warning/10 border-warning flex flex-col gap-3 border-l-4 p-4">
							<div class="flex items-start justify-between gap-3">
								<div class="flex flex-col">
									<span class="text-warning text-xs font-bold tracking-widest uppercase">
										<i class="fa-solid fa-van-shuttle mr-1" aria-hidden="true"></i>Unterwegs{#if scrub != null}{#if sh?.endTime}{` bis ${sh.endTime}`}{/if}{:else if sh?.departedAt}{` seit ${clock(sh.departedAt)}`}{/if}
									</span>
									<span class="font-semibold">{sh?.locationLabel ?? 'Shuttle'}</span>
								</div>
								<span class="text-3xl leading-none font-light">{ids.length}</span>
							</div>
							{@render chips(ids)}
						</article>
					{/each}
					{#each cards as { root, subs } (root.id)}
						<article class="bg-base-200 flex flex-col gap-3 p-4">
							<div class="flex items-start justify-between gap-3">
								<span class="text-lg font-semibold"><i class="fa-solid fa-location-dot text-primary mr-1.5" aria-hidden="true"></i>{root.name}</span>
								<span class="text-3xl leading-none font-light">{total.get(root.id)}</span>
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

			<section class="flex flex-col gap-3" aria-label="Shuttles">
				<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">Shuttles · {day.label}</h2>
				{#if !lage.shuttles.length}
					<p class="text-base-content/60 text-sm">Keine Shuttles an diesem Tag. Shuttles werden im Ablaufplan angelegt.</p>
				{/if}
				{#each [['Unterwegs', moving], ['Als Nächstes', upcoming]] as [title, list] (title)}
					{#if (list as ScheduleItem[]).length}
						<span class="text-xs font-bold tracking-widest uppercase opacity-70">{title} · {(list as ScheduleItem[]).length}</span>
						<div class="grid gap-3 lg:grid-cols-2">
							{#each list as ScheduleItem[] as item (item.id)}
								<ShuttleCard {item} editor={canEdit} onChange={load} {slackTest} />
							{/each}
						</div>
					{/if}
				{/each}
				{#if done.length}
					<details>
						<summary class="cursor-pointer text-xs font-bold tracking-widest uppercase opacity-70">Erledigt · {done.length}</summary>
						<div class="mt-3 grid gap-3 lg:grid-cols-2">
							{#each done as item (item.id)}
								<ShuttleCard {item} editor={canEdit} onChange={load} {slackTest} />
							{/each}
						</div>
					</details>
				{/if}
			</section>
		{/if}

		{#key day.id}
			{#if mode === 'now'}
				<details class="group">
					<summary class="text-primary border-base-300 flex cursor-pointer items-center gap-2 border-b pb-3 text-xl leading-none font-light">
						<i class="fa-solid fa-chevron-right text-sm transition-transform group-open:rotate-90" aria-hidden="true"></i>
						Startorte · {day.label}
					</summary>
					<div class="mt-3">
						<DayStarts
							{day}
							{days}
							{people}
							{groups}
							{locations}
							{canEdit}
							onChange={load}
							bare
							planned={new Map((lage?.starts ?? []).map((s) => [s.personId, s.locationId]))}
						/>
					</div>
				</details>
			{/if}
		{/key}
	{:else}
		<p class="text-base-content/60 text-sm">Noch keine Tage angelegt.</p>
	{/if}
{/if}

{#if editing && lage && day}
	<ItemModal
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
		}}
		onSaved={load}
	/>
{/if}
