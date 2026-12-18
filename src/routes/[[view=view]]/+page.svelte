<script lang="ts">
	import { ask, change } from '$lib/api/raw';
	import { fetchGroups, fetchLocations, fetchPeople } from '$lib/api/places';
	import { onMount, untrack } from 'svelte';
	import EventManager from '$lib/components/EventManager.svelte';
	import { client } from '$lib/api/rumbleClient/client';
	import { fetchDays, isoDate } from '$lib/api/schedule';
	import { errorMessage } from '$lib/api/call';
	import { liveReload } from '$lib/api/live';
	import PeopleManager from '$lib/components/PeopleManager.svelte';
	import LocationsManager from '$lib/components/LocationsManager.svelte';
	import GroupsManager from '$lib/components/GroupsManager.svelte';
	import ScheduleEditor from '$lib/components/ScheduleEditor.svelte';
	import ScheduleCalendar from '$lib/components/ScheduleCalendar.svelte';
	import ImportExport from '$lib/components/ImportExport.svelte';
	import DayTabs from '$lib/components/DayTabs.svelte';
	import MyPresence from '$lib/components/MyPresence.svelte';
	import MyCalendar from '$lib/components/MyCalendar.svelte';
	import type { Presence } from '$lib/presence';
	import ItemDetails from '$lib/components/ItemDetails.svelte';
	import Menu from '$lib/components/Menu.svelte';
	import NowPanel from '$lib/components/NowPanel.svelte';
	import PageHead from '$lib/components/PageHead.svelte';
	import ScheduleList from '$lib/components/ScheduleList.svelte';
	import Segmented from '$lib/components/Segmented.svelte';
	import AppSidebar from '$lib/components/AppSidebar.svelte';
	import { goto } from '$app/navigation';
	import { page } from '$app/state';
	import RolesManager from '$lib/components/RolesManager.svelte';
	import AiAccess from '$lib/components/AiAccess.svelte';
	import Lagebild from '$lib/components/Lagebild.svelte';
	import ShuttleCard from '$lib/components/ShuttleCard.svelte';
	import { can, canSomewhere, isStaff, type Permission } from '$lib/permissions';
	import { formatDayShort } from '$lib/utils/dates';
	import { isShuttle } from '$lib/shuttles';
	import { leavePanel } from '$lib/utils/panel';
	import { navigate, param, paramId, useDay, useOpen } from '$lib/utils/url.svelte';
	import {
		WORKSPACES,
		eventLabel,
		workspaceOf,
		type Event,
		type Group,
		type Location,
		type MessageEntry,
		type Person,
		type ScheduleDay,
		type ScheduleItem,
		type SlackStatus,
		type SlackUser,
		type View,
		type Workspace
	} from '$lib/types';
	import type { PageData } from './$types';

	let { data }: { data: PageData } = $props();

	// Berechtigungen hängen am Login und ändern sich während der Sitzung nicht.
	// svelte-ignore state_referenced_locally
	const access = data.access;
	const staff = isStaff(access);
	const slackAllowed = canSomewhere(access, 'slack.send_test');
	// Berechtigung für die gerade gewählte Veranstaltung.
	const allowed = (perm: Permission) => can(access, perm, selectedEventId);

	// ---- Veranstaltung + Personen/Orte/Gruppen (Orga-Team) -----------------
	let events = $state<Event[]>([]);
	let eventsLoaded = $state(false);
	// Aus der URL, aber nur, wenn man die Veranstaltung sehen darf; sonst die neueste.
	const urlEvent = $derived(paramId('event'));
	const selectedEventId = $derived(
		!eventsLoaded || events.some((e) => e.id === urlEvent) ? urlEvent : (events[0]?.id ?? null)
	);
	// Ansicht im Pfad (/ablauf, /personen, ...), der Rest in den Parametern, siehe $lib/utils/url.svelte.
	// Ohne Pfad: Orga-Team startet im Ablaufplan, alle anderen sehen nur „Mein Plan“.
	const view = $derived<View>(
		(page.params.view as View | undefined) ?? (staff ? 'ablauf' : 'plan')
	);
	let people = $state<Person[]>([]);
	let locations = $state<Location[]>([]);
	let groups = $state<Group[]>([]);
	let scheduleRefreshKey = $state(0);

	function reloadAfterImport() {
		loadPeople();
		loadLocations();
		loadGroups();
		scheduleRefreshKey++;
	}

	async function loadEvents() {
		const rows = await client.query.events({
			id: true,
			editionId: true,
			project: true,
			year: true,
			kind: true,
			name: true
		});
		// Neuester Jahrgang zuerst, wie die Seitenleiste vorwählt.
		events = ([...rows] as Event[]).sort(
			(a, b) => b.year - a.year || a.project.localeCompare(b.project) || a.id - b.id
		);
		eventsLoaded = true;
	}

	async function loadPeople() {
		const id = selectedEventId;
		const rows = id ? await fetchPeople(id).catch(() => []) : [];
		if (id === selectedEventId) people = rows;
	}

	async function loadLocations() {
		const id = selectedEventId;
		const rows = id ? await fetchLocations(id).catch(() => []) : [];
		if (id === selectedEventId) locations = rows;
	}

	async function loadGroups() {
		const id = selectedEventId;
		const rows = id ? await fetchGroups(id).catch(() => []) : [];
		if (id === selectedEventId) groups = rows;
	}

	// ---- Schritt 1: Verbindung -------------------------------------------
	// Der Workspace folgt dem Projekt der gewählten Veranstaltung; von Hand gewählt gilt er nur
	// in dieser Sitzung im Browser und wird bei jeder Anfrage mitgeschickt.
	let status = $state<SlackStatus | null>(null);
	let users = $state<SlackUser[]>([]);
	let refreshing = $state(false);
	let workspaceOverride = $state<Workspace | null>(null);
	const workspace = $derived<Workspace>(
		workspaceOverride ??
			workspaceOf(events.find((e) => e.id === selectedEventId)?.project ?? 'dmun')
	);

	const STATUS = { connected: true, team: true, user: true, age: true, workspace: true } as const;

	async function refreshStatus() {
		status = {
			...(await client.query.slackStatus({ __args: { workspace }, ...STATUS }))
		} as SlackStatus;
	}

	async function loadUsers() {
		const ws = workspace;
		const rows = [
			...(await client.query.slackUsers({
				__args: { workspace: ws },
				id: true,
				realName: true,
				label: true
			}))
		];
		if (ws === workspace) users = rows;
	}

	function changeWorkspace(ws: Workspace) {
		workspaceOverride = ws;
	}

	async function refreshSlack() {
		refreshing = true;
		status = {
			...(await client.mutate.refreshSlack({ __args: { workspace }, ...STATUS }))
		} as SlackStatus;
		await loadUsers();
		refreshing = false;
	}

	// Bei jedem Wechsel des Workspaces Status und Nutzerliste neu holen.
	$effect(() => {
		workspace;
		if (!slackAllowed || !staff) return;
		status = null;
		refreshStatus();
		loadUsers();
	});

	$effect(() => {
		selectedEventId;
		if (staff) {
			loadPeople();
			loadLocations();
			loadGroups();
		}
	});

	onMount(() => {
		if (staff) {
			loadEvents();
		}
	});

	let sendDaysOf = $state.raw<{ eventId: number; days: ScheduleDay[] } | null>(null);
	const sendDays = $derived(
		view === 'versand' && sendDaysOf?.eventId === selectedEventId ? sendDaysOf.days : []
	);
	const sendChosen = useDay(() => sendDays);
	const selectedDayId = $derived(sendChosen.id);

	// ---- Schritt 3: Nachrichten erstellen & pruefen --------------------------
	let messages = $state<MessageEntry[] | null>(null);
	let picks = $state<Record<number, string>>({});
	let includes = $state<Record<number, boolean>>({});
	let building = $state(false);
	// Nur, was sich seit dem letzten Versand geändert hat. Test- und echter Versand haben je einen eigenen Stand.
	let changesOnly = $state(false);
	let builtDayId = $state<number | null>(null);

	async function build() {
		if (!selectedDayId) return;
		building = true;
		const dayId = selectedDayId;
		const ws = workspace;
		try {
			const rows = await client.query.buildMessages({
				__args: {
					dayId,
					workspace,
					...(changesOnly ? { changesSince: testMode ? 'test' : 'live' } : {})
				},
				personId: true,
				kind: true,
				plan: true,
				personName: true,
				slackId: true,
				matchedBy: true,
				nameSlack: true,
				matchScore: true,
				matchQuality: true,
				nItems: true,
				include: true,
				messageHead: true,
				messageBody: true
			});
			// Inzwischen anderer Tag oder Workspace: diese Liste gehört nicht mehr hierher.
			if (dayId !== selectedDayId || ws !== workspace) return;
			messages = rows.map((m) => ({ ...m })) as MessageEntry[];
			builtDayId = dayId;
			picks = {};
			includes = {};
		} finally {
			building = false;
		}
	}

	// Eine Liste gilt nur für den Tag und den Workspace, für die sie erstellt wurde.
	$effect(() => {
		selectedDayId;
		workspace;
		untrack(() => {
			messages = null;
			sendStatus = null;
			reviewFilter = 'all';
		});
	});

	// Auswahl je Person (personId), damit sie beim Entfernen gesendeter Nachrichten nicht verrutscht.
	const recipientOf = (entry: MessageEntry) => picks[entry.personId] ?? entry.nameSlack ?? '';
	// Von Hand eingetragen zählt nur ein Name aus der Liste.
	const slackIdOf = (entry: MessageEntry) => {
		const pick = picks[entry.personId];
		return pick == null || pick === entry.nameSlack
			? entry.slackId
			: (users.find((u) => u.label === pick)?.id ?? null);
	};
	const includedOf = (entry: MessageEntry) => includes[entry.personId] ?? entry.include;

	// „Alles entfällt“ ist auch eine Änderung und kein leerer Zeitplan.
	const isEmpty = (e: MessageEntry) => e.nItems === 0 && e.kind !== 'changes';

	// ---- Prüfliste ------------------------------------------------------------
	let reviewFilter = $state<'all' | 'check' | 'empty' | 'off'>('all');
	// Ohne gültige Zuordnung oder mit unsicherem Treffer, den noch niemand von Hand bestätigt hat.
	const needsCheck = (e: MessageEntry) =>
		!slackIdOf(e) || (picks[e.personId] == null && e.matchQuality !== 'good');
	const REVIEW = {
		all: () => true,
		check: needsCheck,
		empty: isEmpty,
		off: (e: MessageEntry) => !includedOf(e)
	};
	const reviewCounts = $derived({
		all: messages?.length ?? 0,
		check: (messages ?? []).filter(needsCheck).length,
		empty: (messages ?? []).filter(isEmpty).length,
		off: (messages ?? []).filter((e) => !includedOf(e)).length
	});
	const reviewed = $derived((messages ?? []).filter(REVIEW[reviewFilter]));
	const sendCount = $derived((messages ?? []).filter(includedOf).length);
	const emptyIncluded = $derived((messages ?? []).some((e) => isEmpty(e) && includedOf(e)));

	function excludeEmpty() {
		for (const e of messages ?? []) if (isEmpty(e)) includes[e.personId] = false;
	}

	function includedEntries() {
		return (messages ?? []).filter(includedOf);
	}

	function messageText(entry: MessageEntry) {
		return `${entry.messageHead}\n${entry.messageBody}`;
	}

	// ---- Schritt 4: Versenden -------------------------------------------------
	let testMode = $state(true);
	let sending = $state(false);
	let sendStatus = $state<string | null>(null);
	let showConfirmModal = $state(false);

	let confirmSummary = $derived.by(() => {
		const included = includedEntries();
		return {
			total: included.length,
			picked: included.filter((x) => picks[x.personId] != null).length,
			good: included.filter((x) => picks[x.personId] == null && x.matchQuality === 'good').length,
			weak: included.filter((x) => picks[x.personId] == null && x.matchQuality === 'weak').length,
			poor: included.filter((x) => picks[x.personId] == null && x.matchQuality === 'poor').length,
			empty: included.filter(isEmpty).length
		};
	});

	async function doSend() {
		const entries = includedEntries().map((entry) => ({
			recipient: recipientOf(entry) || entry.personName,
			slackId: slackIdOf(entry),
			text: messageText(entry),
			personId: entry.personId,
			plan: entry.plan
		}));
		const eventId = selectedEventId;
		if (eventId == null) return;
		const test = testMode || !allowed('slack.send_live');
		sending = true;
		try {
			const result = await change<{ message: string; failed: number[] }>('sendMessages', {
				entries,
				test,
				eventId,
				workspace,
				dayId: builtDayId
			});
			sendStatus = result.message;
			// Gesendetes fällt sofort aus der Liste, damit ein zweiter Klick nichts doppelt schickt. Nach
			// einem Test des ganzen Plans bleibt sie stehen: dieselbe Liste geht danach an alle.
			if (!test || changesOnly) {
				const sent = new Set(
					entries.map((e) => e.personId).filter((id) => !result.failed.includes(id))
				);
				const rest = (messages ?? []).filter((m) => !sent.has(m.personId));
				messages = rest.length ? rest : null;
			}
		} catch (e) {
			sendStatus = errorMessage(e, 'Versand fehlgeschlagen.');
			return;
		} finally {
			sending = false;
		}
		if (!changesOnly) return;
		await build().catch(() => {
			sendStatus +=
				' Die Liste der Änderungen ließ sich danach nicht neu laden – bitte neu erstellen.';
		});
	}

	function clickSend() {
		if (testMode) {
			doSend();
		} else {
			showConfirmModal = true;
		}
	}

	// ---- Nicht-Admin: nur der eigene Zeitplan ---------------------------------
	let myCalendar = $state<{ since: string; until: string | null } | null>(null);
	let myMatch = $state<{
		name: string;
		personId: number;
		eventId: number;
		presences: Presence[];
	} | null>(null);
	// Alle Veranstaltungen, in deren Jahrgang die Login-E-Mail explizit hinterlegt ist - neueste zuerst.
	let myEvents = $state<Event[]>([]);
	let myDays = $state<{ day: ScheduleDay; items: ScheduleItem[] }[]>([]);
	// Für welches ?event geladen wurde; undefined = noch gar nicht
	let myFor = $state<number | null | undefined>(undefined);
	const myLoaded = $derived(myFor !== undefined);
	const myDay = useDay(() =>
		view === 'plan' && myFor === urlEvent ? myDays.map((d) => d.day) : []
	);
	const myDayId = $derived(myDay.id);
	const myLayout = $derived(param('ansicht') === 'kalender' ? 'calendar' : 'list');
	let myOpenId = $state<number | null>(null);
	// Aus den geladenen Daten, damit der Stand im Panel dem Abhaken folgt.
	const myOpen = $derived(myDays.flatMap((d) => d.items).find((i) => i.id === myOpenId) ?? null);
	async function openMine(item: ScheduleItem | null) {
		if (item && !(await leavePanel())) return;
		myOpenId = item?.id ?? null;
		navigate({ offen: myOpenId });
	}
	useOpen(
		() =>
			view === 'plan' ? myDays.flatMap((d) => d.items).filter((i) => i.dayId === myDayId) : [],
		() => myOpenId,
		openMine
	);
	async function selectMyDay(id: number | null) {
		if (await leavePanel()) navigate({ tag: id });
	}
	let mySelected = $derived(myDays.find((d) => d.day.id === myDayId) ?? null);

	// Eine überholte Antwort (Live-Update, Wechsel) wird verworfen.
	let myRequest = 0;
	async function loadMySchedule() {
		const eventId = urlEvent;
		const mine = ++myRequest;
		const data = await ask<{
			match: { name: string; personId: number; eventId: number; presences: Presence[] } | null;
			events: Event[];
			days: { day: ScheduleDay; items: ScheduleItem[] }[];
			calendar: { since: string; until: string | null } | null;
		}>('mySchedule', { eventId: eventId ?? null });
		if (mine !== myRequest) return;
		myMatch = data.match;
		myCalendar = data.calendar;
		myEvents = data.events;
		// Der Date-Exchange macht aus Datumstexten im JSON Date-Objekte; die App rechnet mit "YYYY-MM-DD".
		const at = (v: Date | string | null) => (v ? new Date(v) : null);
		myDays = data.days.map((d) => ({
			day: { ...d.day, date: isoDate(d.day.date) },
			items: d.items.map((i) => ({
				...i,
				departedAt: at(i.departedAt),
				arrivedAt: at(i.arrivedAt)
			}))
		}));
		myFor = eventId;
	}

	// ---- Navigation -------------------------------------------------------
	// Die vorgewählte Veranstaltung gehört in die URL. Nicht in „Mein Plan“: dort zählen die eigenen.
	$effect(() => {
		if (view !== 'plan' && eventsLoaded && selectedEventId && selectedEventId !== urlEvent)
			navigate({ event: selectedEventId }, true);
	});

	// Welche Ansicht wofür welche Berechtigung braucht - die meisten pro gewählter Veranstaltung.
	const visibleViews = $derived.by(() => {
		const views: View[] = ['plan'];
		if (allowed('schedule.read')) views.push('ablauf');
		if (allowed('shuttles.read')) views.push('lage');
		if (allowed('people.read')) views.push('personen');
		if (allowed('groups.read')) views.push('gruppen');
		if (allowed('locations.read')) views.push('orte');
		if (allowed('slack.send_test')) views.push('versand');
		if (allowed('events.manage') || allowed('data.import') || allowed('data.export'))
			views.push('daten');
		if (canSomewhere(access, 'roles.manage')) views.push('rollen');
		if (canSomewhere(access, 'ai.use') || canSomewhere(access, 'ai.log')) views.push('ki-zugang');
		return views;
	});
	// Fällt die aktuelle Ansicht beim Veranstaltungswechsel weg, zurück zur ersten erlaubten.
	$effect(() => {
		if (staff && !eventsLoaded) return;
		if (visibleViews.includes(view)) return;
		const target = visibleViews.find((v) => v !== 'plan') ?? 'plan';
		goto(`/${target}${page.url.search}`, { replaceState: true, keepFocus: true, noScroll: true });
	});
	const roleLabel = access.globalAdmin ? 'Global Admin' : staff ? 'Orga-Team' : 'Teammitglied';
	let navOpen = $state(false);

	$effect(() => {
		view;
		navOpen = false;
	});
	$effect(() => {
		if (view === 'plan' && myFor !== urlEvent) untrack(() => loadMySchedule());
	});

	// ---- Live: Ablaufplan, Lagebild und „Mein Plan“ laden nach jeder Änderung neu ----
	let live = $state(false);
	const liveView = $derived(['plan', 'ablauf', 'lage'].includes(view) ? view : null);
	// Scheitert eine Abfrage, bleibt der alte Stand. Unveränderte Listen behalten ihre Identität, damit
	// offene Dialoge nicht bei jedem Signal Karte und Route neu laden.
	async function refreshEvent() {
		const id = selectedEventId;
		if (!id) return;
		async function keep<T>(load: Promise<T>, old: T): Promise<T> {
			const next = await load.catch(() => old);
			return JSON.stringify(next) === JSON.stringify(old) ? old : next;
		}
		const [p, l, g] = await Promise.all([
			keep(fetchPeople(id), people),
			keep(fetchLocations(id), locations),
			keep(fetchGroups(id), groups)
		]);
		if (id !== selectedEventId) return;
		people = p;
		locations = l;
		groups = g;
		scheduleRefreshKey++;
	}
	$effect(() => {
		const v = liveView;
		if (!v) return;
		const set = (on: boolean) => (live = on);
		// „Mein Plan“ haben viele gleichzeitig offen, deshalb gestreut.
		return untrack(() =>
			v === 'plan' ? liveReload(() => loadMySchedule(), set, 2000) : liveReload(refreshEvent, set)
		);
	});

	// In „Mein Plan“ wählt die Seitenleiste unter den eigenen Veranstaltungen, sonst unter allen.
	const sidebarEvents = $derived(view === 'plan' ? myEvents : events);
	const sidebarEventId = $derived(view === 'plan' ? (myMatch?.eventId ?? null) : selectedEventId);
	async function selectEvent(id: number) {
		if (!(await leavePanel())) return;
		navOpen = false;
		navigate({ event: id, tag: null, offen: null });
	}

	// Akzentfarbe und Logo folgen der gerade angezeigten Veranstaltung (siehe app.css):
	// in „Mein Plan“ der eigenen, sonst der in der Seitenleiste gewählten. Ohne Auswahl: DMUN.
	const shownEvent = $derived(
		view === 'plan'
			? myEvents.find((e) => e.id === myMatch?.eventId)
			: events.find((e) => e.id === selectedEventId)
	);
	const project = $derived(shownEvent?.project ?? 'dmun');
	// Älterer Jahrgang eines Projekts, für das es schon einen neueren gibt – nur ein Hinweis, kein Schreibschutz.
	const isArchived = $derived(
		!!shownEvent &&
			(view === 'plan' ? myEvents : events).some(
				(e) => e.project === shownEvent.project && e.year > shownEvent.year
			)
	);
	$effect(() => {
		document.documentElement.dataset.project = project;
	});

	// Ein von Hand gewählter Workspace gilt nur bis zum nächsten Veranstaltungswechsel.
	$effect(() => {
		selectedEventId;
		workspaceOverride = null;
	});

	// Slack-Versand braucht einen Tag; die Tage kommen hier direkt, ohne den Editor.
	const sendDay = $derived(sendDays.find((d) => d.id === selectedDayId) ?? null);
	// Tage im Planungsmodus gehen nur an den Test-Channel; der Server prüft dasselbe.
	const liveAllowed = $derived(allowed('slack.send_live') && !sendDay?.planning);
	$effect(() => {
		if (!liveAllowed) testMode = true;
	});
	$effect(() => {
		if (view !== 'versand' || !selectedEventId) return;
		const id = selectedEventId;
		fetchDays(id).then((days) => {
			if (id === selectedEventId) sendDaysOf = { eventId: id, days };
		});
	});
</script>

<div class="drawer lg:drawer-open">
	<input id="app-drawer" type="checkbox" class="drawer-toggle" bind:checked={navOpen} />

	<div class="drawer-content bg-base-100 flex min-h-screen min-w-0 flex-col">
		<div data-theme="dark" class="navbar bg-base-100 text-base-content lg:hidden">
			<label for="app-drawer" class="btn btn-square btn-ghost" aria-label="Navigation öffnen">
				<i class="fa-solid fa-bars" aria-hidden="true"></i>
			</label>
			<span class="px-2 font-bold">TMK-Bot</span>
		</div>

		<main
			class="mx-auto flex w-full max-w-[100rem] flex-col gap-6 px-4 pt-6 pb-12 sm:px-8 lg:px-10 lg:pt-8"
		>
			{#if isArchived && shownEvent}
				<p role="status" class="bg-base-200 flex items-center gap-3 px-4 py-2.5 text-sm">
					<i class="fa-solid fa-box-archive" aria-hidden="true"></i>
					<span>
						Du siehst <strong>{eventLabel(shownEvent)}</strong> aus dem Archiv. Es gibt schon einen neueren
						Jahrgang.
					</span>
				</p>
			{/if}

			{#if view === 'plan'}
				<!-- Eine Fahrt zum Abhaken: in der Liste direkt, aus dem Kalender im Seitenpanel -->
				{#snippet myShuttle(item: ScheduleItem)}
					<ShuttleCard {item} myPersonId={myMatch?.personId} onChange={loadMySchedule} />
				{/snippet}
				<PageHead
					title="Mein Plan"
					text={myMatch
						? `Für ${myMatch.name}${shownEvent ? `, ${eventLabel(shownEvent)}` : ''}`
						: undefined}
					{live}
				>
					{#if myDays.length}
						<Segmented
							label="Ansicht"
							value={myLayout}
							onchange={(v) => navigate({ ansicht: v === 'calendar' ? 'kalender' : null })}
							options={[
								{ id: 'list', label: 'Liste', icon: 'fa-list' },
								{ id: 'calendar', label: 'Kalender', icon: 'fa-calendar-day' }
							]}
						/>
					{/if}
				</PageHead>
				{#if !myLoaded}
					<span class="loading loading-spinner loading-sm" aria-label="Lädt"></span>
				{:else if !myMatch}
					<p class="bg-base-200 max-w-prose p-6">
						Für <strong>{data.email}</strong> gibt es keinen Zeitplan. Bitte das Orga-Team, genau diese
						Adresse bei dir einzutragen.
					</p>
				{:else}
					<div class="flex flex-col gap-1">
						<MyPresence
							personId={myMatch.personId}
							eventId={myMatch.eventId}
							presences={myMatch.presences}
							onChange={loadMySchedule}
						/>
						<MyCalendar eventId={myMatch.eventId} status={myCalendar} onChange={loadMySchedule} />
					</div>
					{#if myDays.length === 0}
						<p class="bg-base-200 p-6">Für dich ist noch nichts eingetragen.</p>
					{:else}
						<NowPanel days={myDays} />
						<DayTabs days={myDays.map((d) => d.day)} bind:selectedId={() => myDayId, selectMyDay} />
						{#if mySelected}
							{#key mySelected.day.id}
								{#if myLayout === 'list'}
									<ScheduleList
										items={mySelected.items}
										date={mySelected.day.date}
										openId={myOpen?.id}
										emptyMessage="An diesem Tag steht nichts an."
										onOpen={openMine}
										shuttle={myShuttle}
									/>
								{:else}
									<ScheduleCalendar
										items={mySelected.items}
										date={mySelected.day.date}
										openId={myOpen?.id}
										emptyMessage="An diesem Tag steht nichts an."
										onOpen={openMine}
									/>
								{/if}
							{/key}
						{/if}
					{/if}
				{/if}
				{#if myOpen}
					{#key myOpen.id}<ItemDetails
							item={myOpen}
							onClose={() => openMine(null)}
							shuttle={isShuttle(myOpen) ? myShuttle : undefined}
						/>{/key}
				{/if}
			{:else if view === 'ablauf'}
				{#key selectedEventId}
					<ScheduleEditor
						{people}
						{locations}
						{groups}
						eventId={selectedEventId}
						refreshKey={scheduleRefreshKey}
						{live}
						canEdit={allowed('schedule.edit')}
						canSeeWarnings={allowed('shuttles.read')}
					/>
				{/key}
			{:else if view === 'lage'}
				{#key selectedEventId}
					<Lagebild
						{people}
						{locations}
						{groups}
						eventId={selectedEventId}
						refreshKey={scheduleRefreshKey}
						{live}
						canEdit={allowed('shuttles.edit')}
						canEditSchedule={allowed('schedule.edit')}
						canSendLive={allowed('slack.send_live')}
						canSendTest={allowed('slack.send_test')}
					/>
				{/key}
			{:else if view === 'personen'}
				<PeopleManager
					{people}
					{groups}
					eventId={selectedEventId}
					canEdit={allowed('people.edit')}
					reload={() => (loadPeople(), loadGroups())}
				/>
			{:else if view === 'gruppen'}
				<GroupsManager
					{groups}
					{people}
					eventId={selectedEventId}
					canEdit={allowed('groups.edit')}
					reload={loadGroups}
				/>
			{:else if view === 'orte'}
				<LocationsManager
					{locations}
					eventId={selectedEventId}
					canEdit={allowed('locations.edit')}
					reload={loadLocations}
				/>
			{:else if view === 'versand'}
				<PageHead
					title="Slack-Versand"
					text="Jede Person bekommt ihren Tag als Direktnachricht. Schick zuerst alles an den Test-Channel."
				>
					<Menu label="Slack-Verbindung: {workspace}">
						{#snippet trigger()}
							{#if !status || refreshing}<span class="loading loading-spinner loading-xs"
								></span>{:else}<span
									class="size-2.5 rounded-full {status.connected ? 'bg-success' : 'bg-error'}"
									aria-hidden="true"
								></span>{/if}
							{workspace}{status && !status.connected ? ' nicht verbunden' : ''}
							<i class="fa-solid fa-chevron-down text-xs" aria-hidden="true"></i>
						{/snippet}
						{#if status?.connected}
							<li class="text-base-content/70 px-3 py-1.5 text-sm">
								{status.team}, als {status.user}{status.age ? `. Stand: ${status.age}` : ''}
							</li>
						{:else if status}
							<li class="px-3 py-1.5 text-sm">
								Keine Verbindung. Für diesen Workspace fehlt das Token, oder Slack antwortet nicht.
							</li>
						{/if}
						<li>
							<button onclick={refreshSlack} disabled={refreshing}>Slack-Konten neu laden</button>
						</li>
						<li class="menu-title">Workspace wechseln</li>
						{#each WORKSPACES as ws (ws)}
							<li>
								<button
									class={ws === workspace ? 'font-bold' : ''}
									aria-pressed={ws === workspace}
									onclick={() => changeWorkspace(ws)}
								>
									{ws}{#if ws === workspace}<i class="fa-solid fa-check ml-auto" aria-hidden="true"
										></i>{/if}
								</button>
							</li>
						{/each}
					</Menu>
				</PageHead>

				{#if !sendDays.length}
					<p class="bg-base-200 p-6">Noch keine Tage. Lege sie zuerst im Ablaufplan an.</p>
				{:else}
					<section class="flex flex-col gap-4" aria-label="Nachrichten erstellen">
						<DayTabs
							days={sendDays}
							bind:selectedId={() => selectedDayId, (id) => navigate({ tag: id })}
						/>
						<div class="flex flex-wrap items-center gap-x-4 gap-y-3">
							<Segmented
								label="Umfang"
								value={changesOnly ? 'changes' : 'full'}
								options={[
									{ id: 'full', label: 'Ganzer Tag' },
									{ id: 'changes', label: 'Nur Änderungen' }
								]}
								disabled={building || sending}
								onchange={(v) => {
									changesOnly = v === 'changes';
									messages = null;
								}}
							/>
							<button
								class="btn btn-sm {messages ? 'btn-outline' : 'btn-primary'}"
								onclick={build}
								disabled={!selectedDayId || building || sending}
							>
								{#if building}<span class="loading loading-spinner loading-xs"></span>{/if}
								{messages ? 'Neu erstellen' : 'Nachrichten erstellen'}
							</button>
							<p class="text-base-content/70 min-w-60 flex-1 text-sm">
								{#if changesOnly}
									Verglichen mit dem letzten {testMode
										? 'Versand an den Test-Channel'
										: 'echten Versand'}. Wer noch nie etwas bekommen hat, bekommt den ganzen Tag.
								{:else}
									Es geht noch nichts raus: Du prüfst zuerst die fertigen Nachrichten.
								{/if}
							</p>
						</div>
					</section>

					{#if messages && !messages.length}
						<p class="bg-base-200 p-6">
							{changesOnly
								? 'Seit dem letzten Versand hat sich an diesem Tag nichts geändert.'
								: 'Für diesen Tag gibt es keine Nachrichten.'}
						</p>
					{:else if messages}
						<section class="flex flex-col gap-3" aria-label="Nachrichten prüfen">
							<div class="flex flex-wrap items-center gap-3">
								<Segmented
									label="Nachrichten filtern"
									bind:value={reviewFilter}
									options={[
										{ id: 'all', label: `Alle ${reviewCounts.all}` },
										{ id: 'check', label: `Zuordnung prüfen ${reviewCounts.check}` },
										{ id: 'empty', label: `Leerer Tag ${reviewCounts.empty}` },
										{ id: 'off', label: `Ausgeschlossen ${reviewCounts.off}` }
									]}
								/>
								{#if emptyIncluded}<button class="btn btn-ghost btn-sm" onclick={excludeEmpty}>
										Leere Tage ausschließen
									</button>{/if}
								{#if changesOnly}
									<span class="text-base-content/70 text-sm">
										{messages.filter((m) => m.kind === 'changes').length} mit Änderungen, {messages.filter(
											(m) => m.kind === 'new'
										).length} bisher ohne Versand
									</span>
								{/if}
							</div>
							<datalist id="slack-users">
								{#each users as u (u.id)}<option value={u.label}></option>{/each}
							</datalist>
							<ul class="border-base-300/70 border-t">
								{#each reviewed as entry (entry.personId)}
									{@const on = includedOf(entry)}
									{@const picked = picks[entry.personId] != null}
									<li class="border-base-300/70 flex items-start gap-3 border-b">
										<label class="flex cursor-pointer px-2 py-3.5">
											<input
												type="checkbox"
												class="checkbox checkbox-sm checkbox-primary"
												checked={on}
												aria-label="An {entry.personName} senden"
												onchange={(e) => (includes[entry.personId] = e.currentTarget.checked)}
											/>
										</label>
										<details class="min-w-0 flex-1 py-3 {on ? '' : 'opacity-55'}">
											<summary
												class="grid cursor-pointer list-none items-baseline gap-x-6 sm:grid-cols-[minmax(0,1fr)_minmax(0,1fr)_minmax(0,1.2fr)_1rem]"
											>
												<span class="truncate font-medium">{entry.personName}</span>
												<span class="text-base-content/75 truncate text-sm">
													{#if recipientOf(entry)}<span class="sr-only">geht an </span>{recipientOf(
															entry
														)}{:else}Niemand zugeordnet{/if}
												</span>
												<span class="flex flex-wrap gap-x-3 text-sm">
													{#if !slackIdOf(entry)}
														<span class="text-danger font-bold">Nicht in Slack gefunden</span>
													{:else if picked}
														<span class="text-base-content/70">Von Hand gewählt</span>
													{:else if entry.matchQuality === 'good'}
														<span class="text-base-content/70">
															{entry.matchedBy === 'email'
																? 'Über die E-Mail'
																: 'Sicher über den Namen'}
														</span>
													{:else if entry.matchQuality === 'weak'}
														<span class="text-caution font-bold">
															Unsicher, {Math.round(entry.matchScore * 100)} % ähnlich
														</span>
													{:else}
														<span class="text-danger font-bold">
															{entry.matchedBy === 'email'
																? 'Name passt nicht zur E-Mail'
																: `Kaum ähnlich, ${Math.round(entry.matchScore * 100)} %`}
														</span>
													{/if}
													{#if isEmpty(entry)}<span class="text-caution">Leerer Tag</span>{/if}
													{#if entry.kind === 'changes'}<span>
															Änderung
														</span>{:else if entry.kind === 'new'}<span>Erster Versand</span>{/if}
												</span>
												<i
													class="fa-solid fa-chevron-down text-xs opacity-60 max-sm:!hidden"
													aria-hidden="true"
												></i>
											</summary>
											<div class="grid gap-4 pt-4 pr-3 lg:grid-cols-[minmax(0,1fr)_minmax(0,2fr)]">
												<div class="flex flex-col gap-1">
													<label class="flex flex-col gap-1">
														<span class="text-sm font-bold">Slack-Konto</span>
														<input
															class="input input-sm w-full"
															list="slack-users"
															value={recipientOf(entry)}
															oninput={(e) => (picks[entry.personId] = e.currentTarget.value)}
														/>
													</label>
													{#if recipientOf(entry) && !slackIdOf(entry)}<p
															class="text-danger text-sm"
														>
															So heißt niemand in Slack. Wähle einen Namen aus den Vorschlägen.
														</p>{/if}
													{#if !picked && entry.matchedBy === 'email' && entry.matchQuality !== 'good'}
														<p class="text-sm">
															Der Slack-Name weicht stark ab. Stimmt die E-Mail unter „Personen“?
														</p>
													{/if}
												</div>
												<div
													class="bg-base-200 max-h-96 overflow-auto px-4 py-3 text-sm leading-relaxed whitespace-pre-wrap"
												>
													{messageText(entry)}
												</div>
											</div>
										</details>
									</li>
								{:else}
									<li class="text-base-content/70 border-base-300/70 border-b py-6 text-sm">
										Hier ist nichts zu tun.
									</li>
								{/each}
							</ul>
						</section>
					{/if}

					{#if sendStatus}<p class="bg-base-200 px-4 py-3" role="status">{sendStatus}</p>{/if}

					{#if messages?.length}
						<!-- Ziel und Knopf stehen zusammen und bleiben im Bild: Beim Klick ist immer sichtbar, wohin es geht. -->
						<section
							aria-label="Versenden"
							class="sticky bottom-0 z-20 -mx-2 flex flex-wrap items-center gap-x-5 gap-y-3 border-t-4 px-4 py-3 shadow-[0_-6px_16px_-12px_rgb(0_0_0/0.5)] {testMode
								? 'border-base-300 bg-base-200'
								: 'border-error bg-base-100'}"
						>
							<Segmented
								label="Ziel"
								value={testMode ? 'test' : 'live'}
								options={[
									{ id: 'test', label: 'Test-Channel' },
									{ id: 'live', label: 'Direktnachrichten', disabled: !liveAllowed }
								]}
								disabled={building || sending}
								onchange={(v) => {
									testMode = v === 'test';
									// „Nur Änderungen“ vergleicht je Ziel mit einem anderen Stand.
									if (changesOnly) build();
								}}
							/>
							<p class="min-w-52 flex-1 text-sm">
								{#if sendDay?.planning}
									Dieser Tag ist im Planungsmodus, deshalb geht nur der Test-Channel.
								{:else if !allowed('slack.send_live')}
									Für den echten Versand fehlt dir die Berechtigung.
								{:else if testMode}
									Alle Nachrichten landen im Test-Channel von {workspace}, niemand wird
									angeschrieben.
								{:else}
									<strong>
										Die Nachrichten gehen wirklich an die Personen.
									</strong>{#if sendDay}{' '}Tag: {sendDay.label}{sendDay.date
											? `, ${formatDayShort(sendDay.date)}`
											: ''}{/if}
								{/if}
							</p>
							<button
								class="btn {testMode ? 'btn-primary' : 'btn-error'}"
								onclick={clickSend}
								disabled={!sendCount || sending || building}
							>
								{#if sending}<span class="loading loading-spinner loading-sm"></span>{:else}<i
										class="fa-solid fa-paper-plane"
										aria-hidden="true"
									></i>{/if}
								{sendCount === 1 ? '1 Nachricht' : `${sendCount} Nachrichten`}
								{testMode ? 'testen' : 'senden…'}
							</button>
						</section>
					{/if}
				{/if}
			{:else if view === 'daten'}
				<PageHead
					title="Veranstaltungen & Daten"
					text="Veranstaltungen verwalten, Masterpläne importieren und exportieren."
				/>
				{#if events.some((e) => can(access, 'events.manage', e.id)) || can(access, 'events.manage')}
					<EventManager
						{events}
						bind:selectedId={
							() => selectedEventId, (id) => navigate({ event: id, tag: null, offen: null })
						}
						canEdit={(id) => can(access, 'events.manage', id)}
						canCreate={can(access, 'events.manage')}
						reload={loadEvents}
					/>
				{/if}
				{#if allowed('data.import') || allowed('data.export')}
					<ImportExport
						eventId={selectedEventId}
						eventName={(() => {
							const e = events.find((x) => x.id === selectedEventId);
							return e ? eventLabel(e) : '';
						})()}
						{people}
						{groups}
						googleAccount={data.googleAccount}
						canImport={allowed('data.import')}
						canExport={allowed('data.export')}
						onImported={reloadAfterImport}
					/>
				{/if}
			{:else if view === 'rollen'}
				<RolesManager {access} {events} />
			{:else if view === 'ki-zugang'}
				<AiAccess {access} event={events.find((e) => e.id === selectedEventId) ?? null} />
			{/if}
		</main>
	</div>

	<div class="drawer-side z-30">
		<label for="app-drawer" aria-label="Navigation schließen" class="drawer-overlay"></label>
		<AppSidebar
			{view}
			{project}
			{visibleViews}
			{roleLabel}
			canCreateEvent={can(access, 'events.manage')}
			email={data.email}
			events={sidebarEvents}
			selectedEventId={sidebarEventId}
			onSelectEvent={selectEvent}
		/>
	</div>
</div>

<!-- ---- Modal: Bestaetigung vor echtem Versand ---------------------------------- -->
{#if showConfirmModal}
	<div class="modal modal-open">
		<div class="modal-box">
			<h3 class="mb-2 text-lg font-bold">
				{confirmSummary.total === 1 ? 'Eine Nachricht' : `${confirmSummary.total} Nachrichten`} wirklich
				senden?
			</h3>
			<p>
				Sie gehen als Direktnachricht im Workspace {workspace} raus und lassen sich nicht zurückholen.
			</p>
			<ul class="list-disc list-inside text-sm mt-2 space-y-1">
				<li>{confirmSummary.good} mit sicherer Zuordnung</li>
				{#if confirmSummary.weak}<li>{confirmSummary.weak} mit unsicherer Zuordnung</li>{/if}
				{#if confirmSummary.poor}<li>{confirmSummary.poor} ohne passende Zuordnung</li>{/if}
				{#if confirmSummary.picked}<li>{confirmSummary.picked} von Hand gewählt</li>{/if}
				{#if confirmSummary.empty}<li>{confirmSummary.empty} mit leerem Tag</li>{/if}
			</ul>
			{#if confirmSummary.poor > 0}
				<div class="alert alert-warning mt-3">
					Einige Nachrichten könnten an die falsche Person gehen. Prüfe sie vorher unter „Zuordnung
					prüfen“.
				</div>
			{/if}
			<div class="modal-action">
				<button class="btn" onclick={() => (showConfirmModal = false)}>Abbrechen</button>
				<button
					class="btn btn-error"
					onclick={() => {
						showConfirmModal = false;
						doSend();
					}}
				>
					Jetzt senden
				</button>
			</div>
		</div>
		<button class="modal-backdrop" onclick={() => (showConfirmModal = false)} aria-label="Schließen"
		></button>
	</div>
{/if}
