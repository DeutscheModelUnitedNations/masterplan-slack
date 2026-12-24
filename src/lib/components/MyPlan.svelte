<script lang="ts">
	// „Mein Plan“: der eigene Zeitplan über die Login-E-Mail, für alle mit und ohne Rolle.
	// Mit ?person=ID der einer anderen Person, nur zum Lesen (Recht people.plan, prüft der Server).
	import { untrack } from 'svelte';
	import { errorMessage } from '#lib/api/call.ts';
	import { ask } from '#lib/api/raw.ts';
	import { isoDate } from '#lib/api/schedule.ts';
	import { liveReload } from '#lib/api/live.ts';
	import type { Presence } from '#lib/presence.ts';
	import { isShuttle } from '#lib/shuttles.ts';
	import { eventLabel, type Event, type ScheduleDay, type ScheduleItem } from '#lib/types.ts';
	import { leavePanel } from '#lib/utils/panel.ts';
	import { todayISO } from '#lib/utils/dates.ts';
	import { navigate, param, paramId, useDay, useOpen } from '#lib/utils/url.svelte.ts';
	import PlanEmpty from './PlanEmpty.svelte';
	import DayTabs from './DayTabs.svelte';
	import ItemDetails from './ItemDetails.svelte';
	import MoreMenu from './MoreMenu.svelte';
	import MyCalendar from './MyCalendar.svelte';
	import MyPresence from './MyPresence.svelte';
	import NowPanel from './NowPanel.svelte';
	import PageHead from './PageHead.svelte';
	import PlanDenied from './PlanDenied.svelte';
	import { DENIED } from '#lib/permissions.ts';
	import ScheduleCalendar from './ScheduleCalendar.svelte';
	import ScheduleList from './ScheduleList.svelte';
	import Segmented from './Segmented.svelte';
	import ShuttleCard from './ShuttleCard.svelte';

	let {
		email,
		events = $bindable([]),
		eventId = $bindable(null)
	}: {
		email: string | null;
		/** Alle Veranstaltungen, in deren Jahrgang die Login-E-Mail steht, neueste zuerst (für die Seitenleiste). */
		events?: Event[];
		/** Die gezeigte eigene Veranstaltung. */
		eventId?: number | null;
	} = $props();

	type Match = { name: string; personId: number; eventId: number; presences: Presence[] };
	let match = $state<Match | null>(null);
	let calendar = $state<{ since: string; until: string | null } | null>(null);
	let days = $state<{ day: ScheduleDay; items: ScheduleItem[] }[]>([]);
	let live = $state(false);
	const urlEvent = $derived(paramId('event'));
	const other = $derived(paramId('person'));
	const wantedKey = $derived(`${urlEvent}/${other}`);
	// Für welches ?event und ?person geladen wurde; undefined = noch gar nicht
	let loadedFor = $state<string | undefined>(undefined);
	let refused = $state('');
	const loaded = $derived(loadedFor !== undefined);
	const chosenDay = useDay(() => (loadedFor === wantedKey ? days.map((d) => d.day) : []));
	const dayId = $derived(chosenDay.id);
	const layout = $derived(param('ansicht') === 'kalender' ? 'calendar' : 'list');
	const selected = $derived(days.find((d) => d.day.id === dayId) ?? null);
	const shownEvent = $derived(events.find((e) => e.id === match?.eventId));

	const own = $derived(other ? null : match);
	let presence = $state<MyPresence>();
	let calendarLink = $state<MyCalendar>();
	// Nach dem letzten eigenen Tag, ohne Tage nach dem Jahr der Veranstaltung
	const over = $derived(
		days.length
			? days.every((d) => d.day.date != null && d.day.date < todayISO())
			: (shownEvent?.year ?? 0) < new Date().getFullYear()
	);

	let openId = $state<number | null>(null);
	// Aus den geladenen Daten, damit der Stand im Panel dem Abhaken folgt.
	const open = $derived(days.flatMap((d) => d.items).find((i) => i.id === openId) ?? null);
	async function openItem(item: ScheduleItem | null) {
		if (item && !(await leavePanel())) return;
		openId = item?.id ?? null;
		navigate({ offen: openId });
	}
	useOpen(
		() => days.flatMap((d) => d.items).filter((i) => i.dayId === dayId),
		() => openId,
		openItem
	);
	async function selectDay(id: number | null) {
		if (await leavePanel()) navigate({ tag: id });
	}

	// Eine überholte Antwort (Live-Update, Wechsel) wird verworfen.
	let request = 0;
	async function load() {
		const wanted = wantedKey;
		const mine = ++request;
		type Plan = {
			match: Match | null;
			events: Event[];
			days: { day: ScheduleDay; items: ScheduleItem[] }[];
			calendar: { since: string; until: string | null } | null;
		};
		let data: Plan;
		let problem = '';
		if (other) {
			try {
				data = await ask<Plan>('personSchedule', { personId: other, eventId: urlEvent ?? 0 });
			} catch (e) {
				data = { match: null, events: [], days: [], calendar: null };
				problem = errorMessage(e);
			}
		} else data = await ask<Plan>('mySchedule', { eventId: urlEvent });
		if (mine !== request) return;
		refused = problem;
		match = data.match;
		calendar = data.calendar;
		events = data.events;
		eventId = data.match?.eventId ?? null;
		// Der Date-Exchange macht aus Datumstexten im JSON Date-Objekte; die App rechnet mit "YYYY-MM-DD".
		const at = (v: Date | string | null) => (v ? new Date(v) : null);
		days = data.days.map((d) => ({
			day: { ...d.day, date: isoDate(d.day.date) },
			items: d.items.map((i) => ({
				...i,
				departedAt: at(i.departedAt),
				arrivedAt: at(i.arrivedAt)
			}))
		}));
		loadedFor = wanted;
	}

	$effect(() => {
		if (loadedFor !== wantedKey) untrack(() => load());
	});
	// „Mein Plan“ haben viele gleichzeitig offen, deshalb gestreut.
	$effect(() => untrack(() => liveReload(load, (on) => (live = on), 2000)));
</script>

<!-- Eine Fahrt zum Abhaken: in der Liste direkt, aus dem Kalender im Seitenpanel -->
{#snippet myShuttle(item: ScheduleItem)}
	<ShuttleCard {item} myPersonId={other ? null : match?.personId} onChange={load} />
{/snippet}
<PageHead
	help={other ? undefined : 'plan'}
	title={other ? `Plan${match ? ` von ${match.name}` : ''}` : 'Mein Plan'}
	note={!match
		? undefined
		: other
			? `So sieht die Person „Mein Plan“${shownEvent ? ` in ${eventLabel(shownEvent)}` : ''}. Hier kannst du nur lesen.`
			: `Für ${match.name}${shownEvent ? `, ${eventLabel(shownEvent)}` : ''}`}
	live={live && !refused}
>
	{#if days.length}
		<Segmented
			label="Ansicht"
			compact
			value={layout}
			onchange={(v) => navigate({ ansicht: v === 'calendar' ? 'kalender' : null })}
			options={[
				{ id: 'list', label: 'Liste', icon: 'ph-list-bullets' },
				{ id: 'calendar', label: 'Kalender', icon: 'ph-calendar-dot' }
			]}
		/>
	{/if}
	{#if own}
		<MoreMenu eventId={own.eventId}>
			<li>
				<button onclick={() => presence?.open()}>
					<i class="ph-duotone ph-calendar-check" aria-hidden="true"></i> Anwesenheit
				</button>
			</li>
			<li>
				<button onclick={() => calendarLink?.open()}>
					<i class="ph-duotone ph-calendar-plus" aria-hidden="true"></i> Kalender-Abo
				</button>
			</li>
		</MoreMenu>
	{/if}
</PageHead>
{#if own}
	<MyPresence
		bind:this={presence}
		personId={own.personId}
		eventId={own.eventId}
		presences={own.presences}
		ask={!over}
		onChange={load}
	/>
	<MyCalendar bind:this={calendarLink} eventId={own.eventId} status={calendar} onChange={load} />
{/if}
{#if !loaded}
	<span class="loading loading-spinner loading-sm" aria-label="Lädt"></span>
{:else if !match && other && refused === DENIED}
	<PlanDenied />
{:else if !match && other}
	<p class="bg-base-200 max-w-prose p-6">{refused}</p>
{:else if !match}
	<div class="bg-base-200 flex max-w-prose items-center gap-6 p-6">
		<img src="/maskottchen/agenda.webp" alt="" class="h-32 w-auto shrink-0" />
		<p>
			Für <strong>{email}</strong> gibt es keinen Zeitplan. Bitte das Orga-Team, genau diese Adresse bei
			dir einzutragen.
		</p>
	</div>
{:else}
	{#if days.length === 0}
		{#if other}<p class="bg-base-200 p-6">Für diese Person ist noch nichts eingetragen.</p>
		{:else}<PlanEmpty />{/if}
	{:else}
		<div data-tour="jetzt"><NowPanel {days} /></div>
		<DayTabs days={days.map((d) => d.day)} bind:selectedId={() => dayId, selectDay} />
		{#if selected}
			{#key selected.day.id}
				{#if layout === 'list'}
					<ScheduleList
						items={selected.items}
						date={selected.day.date}
						openId={open?.id}
						emptyMessage="An diesem Tag steht nichts an."
						onOpen={openItem}
						shuttle={myShuttle}
					/>
				{:else}
					<ScheduleCalendar
						items={selected.items}
						date={selected.day.date}
						openId={open?.id}
						emptyMessage="An diesem Tag steht nichts an."
						onOpen={openItem}
					/>
				{/if}
			{/key}
		{/if}
	{/if}
{/if}
{#if open}
	{#key open.id}<ItemDetails
			item={open}
			onClose={() => openItem(null)}
			shuttle={isShuttle(open) ? myShuttle : undefined}
		/>{/key}
{/if}
