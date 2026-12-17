<script lang="ts">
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
	import NowPanel from '$lib/components/NowPanel.svelte';
	import AppSidebar from '$lib/components/AppSidebar.svelte';
	import { goto } from '$app/navigation';
	import { page } from '$app/state';
	import RolesManager from '$lib/components/RolesManager.svelte';
	import Lagebild from '$lib/components/Lagebild.svelte';
	import ShuttleCard from '$lib/components/ShuttleCard.svelte';
	import { isShuttle } from '$lib/shuttles';
	import { can, canSomewhere, isStaff, type Permission } from '$lib/permissions';
	import { pickInitialDay } from '$lib/utils/dates';
	import { WORKSPACES, eventLabel, workspaceOf, type Event, type Group, type Location, type MessageEntry, type Person, type ScheduleDay, type ScheduleItem, type SlackStatus, type SlackUser, type View, type Workspace } from '$lib/types';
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
	let selectedEventId = $state<number | null>(null);
	let eventsLoaded = $state(false);
	let people = $state<Person[]>([]);
	let locations = $state<Location[]>([]);
	let groups = $state<Group[]>([]);
	let selectedDayId = $state<number | null>(null);
	let scheduleRefreshKey = $state(0);

	function reloadAfterImport() {
		loadPeople();
		loadLocations();
		loadGroups();
		scheduleRefreshKey++;
	}

	async function loadEvents() {
		const rows = await client.query.events({ id: true, editionId: true, project: true, year: true, kind: true, name: true });
		// Neuester Jahrgang zuerst, wie die Seitenleiste vorwählt.
		events = ([...rows] as Event[]).sort((a, b) => b.year - a.year || a.project.localeCompare(b.project) || a.id - b.id);
		eventsLoaded = true;
		// Aus der URL vorgewählt, aber nur, wenn man die Veranstaltung auch sehen darf.
		if (!events.some((e) => e.id === selectedEventId)) selectedEventId = events[0]?.id ?? null;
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
	let showWorkspaceModal = $state(false);
	let workspaceOverride = $state<Workspace | null>(null);
	const workspace = $derived<Workspace>(
		workspaceOverride ?? workspaceOf(events.find((e) => e.id === selectedEventId)?.project ?? 'dmun')
	);

	const STATUS = { connected: true, team: true, user: true, age: true, workspace: true } as const;

	async function refreshStatus() {
		status = { ...(await client.query.slackStatus({ __args: { workspace }, ...STATUS })) } as SlackStatus;
	}

	async function loadUsers() {
		const ws = workspace;
		const rows = [...(await client.query.slackUsers({ __args: { workspace: ws }, id: true, realName: true, label: true }))];
		if (ws === workspace) users = rows;
	}

	function changeWorkspace(ws: Workspace) {
		showWorkspaceModal = false;
		workspaceOverride = ws;
	}

	async function refreshSlack() {
		refreshing = true;
		status = { ...(await client.mutate.refreshSlack({ __args: { workspace }, ...STATUS })) } as SlackStatus;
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
		} else {
			loadMySchedule();
		}
	});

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
		try {
			const rows = await client.query.buildMessages({
				__args: { dayId, workspace, ...(changesOnly ? { changesSince: testMode ? 'test' : 'live' } : {}) },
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
			messages = rows.map((m) => ({ ...m })) as MessageEntry[];
			builtDayId = dayId;
			picks = {};
			includes = {};
		} finally {
			building = false;
		}
	}

	// Auswahl je Person (personId), damit sie beim Entfernen gesendeter Nachrichten nicht verrutscht.
	const recipientOf = (entry: MessageEntry) => picks[entry.personId] ?? entry.nameSlack ?? '';
	// Von Hand eingetragen zählt nur ein Name aus der Liste.
	const slackIdOf = (entry: MessageEntry) => {
		const pick = picks[entry.personId];
		return pick == null || pick === entry.nameSlack ? entry.slackId : (users.find((u) => u.label === pick)?.id ?? null);
	};
	const includedOf = (entry: MessageEntry) => includes[entry.personId] ?? entry.include;

	// „Alles entfällt“ ist auch eine Änderung und kein leerer Zeitplan.
	const isEmpty = (e: MessageEntry) => e.nItems === 0 && e.kind !== 'changes';
	let hasEmpty = $derived((messages ?? []).some(isEmpty));

	function excludeEmpty() {
		(messages ?? []).forEach((e) => {
			if (isEmpty(e)) includes[e.personId] = false;
		});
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
			const result = (await client.mutate.sendMessages({
				__args: { entries, test, eventId, workspace, dayId: builtDayId }
			} as never)) as unknown as { message: string; failed: number[] };
			sendStatus = result.message;
			// Gesendetes fällt sofort aus der Liste, damit ein zweiter Klick nichts doppelt schickt. Nach
			// einem Test des ganzen Plans bleibt sie stehen: dieselbe Liste geht danach an alle.
			if (!test || changesOnly) {
				const sent = new Set(entries.map((e) => e.personId).filter((id) => !result.failed.includes(id)));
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
			sendStatus += ' Die Liste der Änderungen ließ sich danach nicht neu laden – bitte „Nachrichten erstellen“ klicken.';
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
	let myMatch = $state<{ name: string; personId: number; eventId: number } | null>(null);
	// Alle Veranstaltungen, in deren Jahrgang die Login-E-Mail explizit hinterlegt ist - neueste zuerst.
	let myEvents = $state<Event[]>([]);
	let myDays = $state<{ day: ScheduleDay; items: ScheduleItem[] }[]>([]);
	let myLoaded = $state(false);
	let myDayId = $state<number | null>(null);
	let mySelected = $derived(myDays.find((d) => d.day.id === myDayId) ?? null);

	// Zuletzt gewählte Veranstaltung; eine überholte Antwort (Live-Update, Wechsel) wird verworfen.
	let myWanted: number | undefined;
	let myRequest = 0;
	async function loadMySchedule(eventId = myWanted) {
		myWanted = eventId;
		const mine = ++myRequest;
		const data = (await client.query.mySchedule({ __args: { eventId: eventId ?? null } } as never)) as unknown as {
			match: { name: string; personId: number; eventId: number } | null;
			events: Event[];
			days: { day: ScheduleDay; items: ScheduleItem[] }[];
		};
		if (mine !== myRequest) return;
		myMatch = data.match;
		myEvents = data.events;
		// Der Date-Exchange macht aus Datumstexten im JSON Date-Objekte; die App rechnet mit "YYYY-MM-DD".
		const at = (v: Date | string | null) => (v ? new Date(v) : null);
		myDays = data.days.map((d) => ({
			day: { ...d.day, date: isoDate(d.day.date) },
			items: d.items.map((i) => ({ ...i, departedAt: at(i.departedAt), arrivedAt: at(i.arrivedAt) }))
		}));
		// Nach dem Abhaken denselben Tag behalten.
		if (!myDays.some((d) => d.day.id === myDayId)) myDayId = pickInitialDay(myDays.map((d) => d.day))?.id ?? null;
		myLoaded = true;
	}

	// ---- Navigation -------------------------------------------------------
	// Die Ansicht steht im Pfad (/ablauf, /personen, ...), die Veranstaltung in ?event=ID.
	// Ohne Pfad: Orga-Team startet im Ablaufplan, alle anderen sehen nur „Mein Plan“.
	const view = $derived<View>((page.params.view as View | undefined) ?? (staff ? 'ablauf' : 'plan'));
	const urlEvent = $derived(Number(page.url.searchParams.get('event')) || null);
	// URL -> Auswahl (geteilter Link, Zurück-Button) ...
	$effect(() => {
		if (urlEvent && urlEvent !== untrack(() => selectedEventId)) selectedEventId = urlEvent;
	});
	// ... und Auswahl -> URL. Ersetzt den Verlaufseintrag: Zurück springt zwischen Ansichten, nicht Veranstaltungen.
	$effect(() => {
		const id = selectedEventId;
		if (!id || id === untrack(() => urlEvent)) return;
		const url = new URL(untrack(() => page.url));
		url.searchParams.set('event', String(id));
		goto(url, { replaceState: true, keepFocus: true, noScroll: true });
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
		if (allowed('events.manage') || allowed('data.import') || allowed('data.export')) views.push('daten');
		if (canSomewhere(access, 'roles.manage')) views.push('rollen');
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

	const VIEW_TEXT: Record<View, { title: string; text: string }> = {
		plan: { title: 'Mein Plan', text: 'Dein eigener Ablauf – wann du wo sein musst und was zu tun ist.' },
		ablauf: { title: 'Ablaufplan', text: 'Der zentrale Masterplan. Jede Person bekommt daraus ihren eigenen Auszug.' },
		lage: { title: 'Lagebild', text: 'Wer gerade wo ist – aus Startorten und Shuttles. Mit Warnungen, wenn Plan und Shuttles nicht zusammenpassen.' },
		personen: { title: 'Personen', text: 'Wer im Team ist – mit Login-E-Mail, ohne die niemand den eigenen Plan sieht.' },
		gruppen: { title: 'Gruppen', text: 'Teams, die im Ablaufplan gemeinsam eingeteilt werden.' },
		orte: { title: 'Orte', text: 'Räume und Treffpunkte mit Kartenposition.' },
		versand: { title: 'Slack-Versand', text: 'Jede Person bekommt ihren Auszug als Direktnachricht. Zuerst immer an den Test-Channel.' },
		daten: { title: 'Veranstaltungen & Daten', text: 'Veranstaltungen anlegen und den Masterplan aus Excel oder Google Sheets importieren und dorthin exportieren.' },
		rollen: { title: 'Rollen', text: 'Berechtigungen zu Rollen bündeln und per E-Mail zuweisen – für alle Veranstaltungen oder einen Jahrgang.' }
	};

	$effect(() => {
		view;
		navOpen = false;
	});
	$effect(() => {
		if (view === 'plan' && !myLoaded) loadMySchedule();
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
		const [p, l, g] = await Promise.all([keep(fetchPeople(id), people), keep(fetchLocations(id), locations), keep(fetchGroups(id), groups)]);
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
		return untrack(() => (v === 'plan' ? liveReload(() => loadMySchedule(), set, 2000) : liveReload(refreshEvent, set)));
	});

	// In „Mein Plan“ wählt die Seitenleiste unter den eigenen Veranstaltungen, sonst unter allen.
	const sidebarEvents = $derived(view === 'plan' ? myEvents : events);
	const sidebarEventId = $derived(view === 'plan' ? (myMatch?.eventId ?? null) : selectedEventId);
	function selectEvent(id: number) {
		if (view === 'plan') loadMySchedule(id);
		else selectedEventId = id;
	}

	// Akzentfarbe und Logo folgen der gerade angezeigten Veranstaltung (siehe app.css):
	// in „Mein Plan“ der eigenen, sonst der in der Seitenleiste gewählten. Ohne Auswahl: DMUN.
	const shownEvent = $derived(
		view === 'plan' ? myEvents.find((e) => e.id === myMatch?.eventId) : events.find((e) => e.id === selectedEventId)
	);
	const project = $derived(shownEvent?.project ?? 'dmun');
	// Älterer Jahrgang eines Projekts, für das es schon einen neueren gibt – nur ein Hinweis, kein Schreibschutz.
	const isArchived = $derived(
		!!shownEvent && (view === 'plan' ? myEvents : events).some((e) => e.project === shownEvent.project && e.year > shownEvent.year)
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
	let sendDays = $state<ScheduleDay[]>([]);
	$effect(() => {
		if (view !== 'versand' || !selectedEventId) return;
		const id = selectedEventId;
		sendDays = [];
		fetchDays(id).then((days) => {
			if (id !== selectedEventId) return;
			sendDays = days;
			if (!sendDays.some((x) => x.id === selectedDayId)) selectedDayId = pickInitialDay(sendDays)?.id ?? null;
		});
	});
</script>

<svelte:head>
	<title>DMUN TMK-Bot</title>
</svelte:head>

<div class="drawer lg:drawer-open">
	<input id="app-drawer" type="checkbox" class="drawer-toggle" bind:checked={navOpen} />

	<div class="drawer-content bg-base-100 flex min-h-screen min-w-0 flex-col">
		<div data-theme="dark" class="navbar bg-base-100 text-base-content lg:hidden">
			<label for="app-drawer" class="btn btn-square btn-ghost" aria-label="Navigation öffnen">
				<i class="fa-solid fa-bars" aria-hidden="true"></i>
			</label>
			<span class="px-2 font-bold">TMK-Bot</span>
		</div>

		<main class="mx-auto flex w-full max-w-6xl flex-col gap-8 px-4 pt-8 pb-12 sm:px-12">
			<header class="flex flex-col gap-3">
				<span aria-hidden="true" class="bg-accent h-2 w-16 rounded-full"></span>
				<h1 class="text-primary text-3xl leading-none font-bold">{VIEW_TEXT[view].title}</h1>
				<p class="text-base-content/70 max-w-prose">{VIEW_TEXT[view].text}</p>
				{#if live && (view === 'plan' || view === 'ablauf')}
					<p class="text-base-content/60 text-sm" title="Änderungen erscheinen von selbst"><i class="fa-solid fa-circle text-success mr-1 text-[0.5rem]" aria-hidden="true"></i>Live</p>
				{/if}
				{#if isArchived}
					<div role="status" class="bg-base-200 flex items-center gap-3 px-5 py-4 text-sm">
						<i class="fa-duotone fa-box-archive text-primary text-xl" aria-hidden="true"></i>
						<span><strong>Archiv · {shownEvent ? eventLabel(shownEvent) : ''}</strong> – es gibt bereits einen neueren Jahrgang dieses Projekts.</span>
					</div>
				{/if}
			</header>

			{#if view === 'plan'}
				<section class="flex flex-col gap-4">
			{#if !myLoaded}
				<span class="loading loading-spinner loading-sm"></span>
			{:else if !myMatch}
				<p class="text-base-content/60">
					Für {data.email} wurde kein Zeitplan gefunden. Bitte bei den Organisator:innen melden, damit diese
					E-Mail-Adresse bei dir hinterlegt wird.
				</p>
			{:else}
				<p class="text-sm text-base-content/60">
					Zeitplan für <strong>{myMatch.name}</strong>
					{#if myEvents.length <= 1}· {eventLabel(myEvents[0])}{/if}
				</p>
				{#if myDays.length === 0}
					<p class="text-base-content/60">Noch keine Programmpunkte für dich eingetragen.</p>
				{/if}
				<NowPanel days={myDays} />
				<DayTabs days={myDays.map((d) => d.day)} bind:selectedId={myDayId} />
				{#if mySelected && mySelected.items.some(isShuttle)}
					<div class="flex flex-col gap-2">
						{#each mySelected.items.filter(isShuttle) as item (item.id)}
							<ShuttleCard {item} myPersonId={myMatch.personId} onChange={() => loadMySchedule(myMatch?.eventId)} />
						{/each}
					</div>
				{/if}
				{#if mySelected}
					{#key mySelected.day.id}
						<ScheduleCalendar
							items={mySelected.items}
							date={mySelected.day.date}
							emptyMessage="Keine Programmpunkte an diesem Tag."
						/>
					{/key}
				{/if}
			{/if}
				</section>
			{:else if view === 'ablauf'}
				<ScheduleEditor {people} {locations} {groups} eventId={selectedEventId} bind:selectedDayId refreshKey={scheduleRefreshKey} canEdit={allowed('schedule.edit')} canSeeWarnings={allowed('shuttles.read')} />
			{:else if view === 'lage'}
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
			{:else if view === 'personen'}
				<PeopleManager {people} eventId={selectedEventId} canEdit={allowed('people.edit')} reload={loadPeople} />
			{:else if view === 'gruppen'}
				<GroupsManager {groups} {people} eventId={selectedEventId} canEdit={allowed('groups.edit')} reload={loadGroups} />
			{:else if view === 'orte'}
				<LocationsManager {locations} eventId={selectedEventId} canEdit={allowed('locations.edit')} reload={loadLocations} />
			{:else if view === 'versand'}
			<!-- Step 2 -->
			<div class="flex flex-col">
				<div class="flex flex-col gap-4">
					<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">
						Verbindung
					</h2>

					{#if status?.connected}
						<div class="flex items-center gap-2 text-sm">
							<span class="w-2.5 h-2.5 rounded-full bg-success"></span>
							<span class="font-semibold">Verbunden</span>
						</div>
						<div class="text-sm">
							Workspace <strong>{status.team}</strong> · User <strong>{status.user}</strong>
						</div>
						{#if status.age}
							<div class="text-xs text-base-content/60">Daten aktualisiert: {status.age}</div>
						{/if}
					{:else if status}
						<div class="flex items-center gap-2 text-sm">
							<span class="w-2.5 h-2.5 rounded-full bg-error"></span>
							<span class="font-semibold">Nicht verbunden</span>
						</div>
					{:else}
						<span class="loading loading-spinner loading-sm"></span>
					{/if}

					<div class="grid gap-2">
						<button class="btn btn-outline btn-primary btn-sm" onclick={() => (showWorkspaceModal = true)}>
							<i class="fa-solid fa-right-left"></i> Workspace wechseln
						</button>
						<button class="btn btn-outline btn-secondary btn-sm" onclick={refreshSlack} disabled={refreshing}>
							{#if refreshing}
								<span class="loading loading-spinner loading-xs"></span>
							{:else}
								<i class="fa-solid fa-rotate"></i>
							{/if}
							Slack-Daten aktualisieren
						</button>
					</div>
				</div>
			</div>

				<DayTabs days={sendDays} bind:selectedId={selectedDayId} />
			<!-- Step 3 -->
			<div class="flex flex-col">
				<div class="flex flex-col gap-4">
					<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">
						Nachrichten erstellen & prüfen
					</h2>
					<p class="text-sm text-base-content/60 -mt-2">
						Treffer prüfen, Empfänger ggf. korrigieren, dann versenden.
					</p>

					<div>
						<label class="label cursor-pointer justify-start gap-2">
							<input type="checkbox" class="toggle" bind:checked={changesOnly} onchange={() => (messages = null)} />
							<span class="label-text">Nur Änderungen seit dem letzten Versand</span>
						</label>
						<p class="text-xs text-base-content/60">
							{#if changesOnly}
								Verglichen mit dem letzten {testMode ? 'Versand an den Test-Channel' : 'echten Versand'} dieses Tages. Wer noch nie etwas bekommen hat, bekommt den ganzen Plan.
							{:else}
								Alle Personen bekommen den ganzen Plan des Tages.
							{/if}
						</p>
					</div>

					<div class="flex justify-between items-center flex-wrap gap-2 mb-2">
						<button class="btn btn-outline btn-sm" onclick={excludeEmpty} disabled={!hasEmpty}>
							<i class="fa-solid fa-eraser"></i> Leere Zeitpläne ausschließen
						</button>
						<button class="btn btn-primary" onclick={build} disabled={!selectedDayId || building}>
							{#if building}
								<span class="loading loading-spinner loading-sm"></span>
							{:else}
								<i class="fa-solid fa-wand-magic-sparkles"></i>
							{/if}
							Nachrichten erstellen
						</button>
					</div>

					{#if !messages}
						<p class="text-base-content/60">
							Noch keine Nachrichten erstellt. Tag wählen und auf „Nachrichten erstellen" klicken.
						</p>
					{:else if changesOnly && !messages.length}
						<p class="text-base-content/60">Keine Änderungen seit dem letzten Versand.</p>
					{:else}
						{#if changesOnly}
							<p class="text-sm">
								<strong>{messages.filter((m) => m.kind === 'changes').length}</strong> Personen mit Änderungen, <strong>{messages.filter((m) => m.kind === 'new').length}</strong> noch ohne Versand.
							</p>
						{/if}
						<datalist id="slack-users">
							{#each users as u (u.id)}
								<option value={u.label}></option>
							{/each}
						</datalist>
						<div class="flex flex-col gap-2">
							{#each messages as entry (entry.personId)}
								<div class="bg-base-200">
									<div class="flex flex-col gap-2 p-4">
										<div class="flex justify-between items-start flex-wrap gap-2">
											<div>
												<div class="font-semibold">{entry.personName}</div>
												<div class="text-sm text-base-content/60">
													{#if entry.matchedBy === 'email'}
														Über die E-Mail: {entry.nameSlack}
													{:else}
														Ähnlichster Name: {entry.nameSlack ?? '—'} · {Math.round(entry.matchScore * 100)}% Ähnlichkeit
													{/if}
												</div>
												{#if entry.matchedBy === 'email' && entry.matchQuality !== 'good'}
													<div class="text-sm font-semibold"><i class="fa-solid fa-triangle-exclamation text-warning" aria-hidden="true"></i> Der Slack-Name weicht stark ab. Stimmt die E-Mail dieser Person?</div>
												{/if}
											</div>
											<div class="flex gap-1">
												{#if entry.matchQuality === 'good'}
													<span class="badge badge-primary">Sicher</span>
												{:else if entry.matchQuality === 'weak'}
													<span class="badge badge-warning">Unsicher</span>
												{:else}
													<span class="badge badge-error">Kein guter Treffer</span>
												{/if}
												{#if entry.kind === 'changes'}
													<span class="badge badge-info">Änderung</span>
												{:else if entry.kind === 'new'}
													<span class="badge badge-ghost">Noch nie gesendet</span>
												{/if}
												{#if isEmpty(entry)}
													<span class="badge badge-ghost">Leerer Zeitplan</span>
												{/if}
											</div>
										</div>

										<div class="grid grid-cols-1 sm:grid-cols-[1fr_auto] gap-3 items-end">
											<fieldset class="fieldset">
												<legend class="fieldset-legend">Slack-Empfänger</legend>
												<input
													class="input input-bordered w-full"
													list="slack-users"
													value={recipientOf(entry)}
													oninput={(e) => (picks[entry.personId] = (e.target as HTMLInputElement).value)}
												/>
												{#if recipientOf(entry) && !slackIdOf(entry)}<p class="text-error text-xs">Niemand in der Slack-Liste heißt so. Bitte aus den Vorschlägen wählen.</p>{/if}
											</fieldset>
											<label class="label cursor-pointer gap-2">
												<span class="label-text">Senden</span>
												<input
													type="checkbox"
													class="toggle toggle-primary"
													checked={includedOf(entry)}
													onchange={(e) => (includes[entry.personId] = (e.target as HTMLInputElement).checked)}
												/>
											</label>
										</div>

										<pre class="tmk-msg text-xs bg-base-100 border border-base-300 p-3 max-h-[340px] overflow-auto whitespace-pre-wrap">{entry.messageHead}
{entry.messageBody}</pre>
									</div>
								</div>
							{/each}
						</div>
					{/if}
				</div>
			</div>

			<!-- Step 4 -->
			<div class="flex flex-col">
				<div class="flex flex-col gap-4">
					<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">
						Versenden
					</h2>

					<div class="flex flex-col sm:flex-row items-center gap-4">
						<div class="flex-1">
							<label class="label cursor-pointer justify-start gap-2">
								<input type="checkbox" class="toggle" bind:checked={testMode} disabled={!allowed('slack.send_live')} onchange={() => changesOnly && (messages = null)} />
								<span class="label-text">An Test-Channel senden (kein Versand an echte User)</span>
							</label>
							<p class="text-xs text-base-content/60">
								{#if sendDays.find((d) => d.id === selectedDayId)?.planning}
									Dieser Tag ist im Planungsmodus: Es geht nur der Test-Channel.
								{:else}
									Test-Schalter zuerst ausschalten, um wirklich zu versenden.
								{/if}
							</p>
						</div>
						<button
							class="btn btn-primary btn-lg"
							onclick={clickSend}
							disabled={!messages || messages.length === 0 || sending || building}
						>
							{#if sending}
								<span class="loading loading-spinner"></span>
							{:else}
								<i class="fa-solid fa-paper-plane"></i>
							{/if}
							Nachrichten versenden
						</button>
					</div>

					{#if sendStatus}
						<div class="alert alert-info" role="status">{sendStatus}</div>
					{/if}
				</div>
			</div>
			{:else if view === 'daten'}
				{#if allowed('events.manage') || can(access, 'events.manage')}
					<EventManager
						{events}
						bind:selectedId={selectedEventId}
						canEdit={allowed('events.manage')}
						canCreate={can(access, 'events.manage')}
						reload={loadEvents}
					/>
				{/if}
				{#if allowed('data.import') || allowed('data.export')}
				<ImportExport
					eventId={selectedEventId}
					eventName={(() => { const e = events.find((x) => x.id === selectedEventId); return e ? eventLabel(e) : ''; })()}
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

<!-- ---- Modal: Workspace wechseln ------------------------------------------ -->
{#if showWorkspaceModal}
	<div class="modal modal-open">
		<div class="modal-box">
			<h3 class="font-bold text-lg mb-4">Wähle den Workspace aus</h3>
			<div class="flex flex-wrap gap-2">
				{#each WORKSPACES as ws (ws)}
					<button class="btn btn-outline" onclick={() => changeWorkspace(ws)}>{ws}</button>
				{/each}
			</div>
			<div class="modal-action">
				<button class="btn" onclick={() => (showWorkspaceModal = false)}>Abbrechen</button>
			</div>
		</div>
		<button class="modal-backdrop" onclick={() => (showWorkspaceModal = false)} aria-label="Schließen"></button>
	</div>
{/if}

<!-- ---- Modal: Bestaetigung vor echtem Versand ---------------------------------- -->
{#if showConfirmModal}
	<div class="modal modal-open">
		<div class="modal-box">
			<h3 class="font-bold text-lg mb-2">Echte Nachrichten versenden?</h3>
			<p><strong>{confirmSummary.total}</strong> Nachricht(en) gehen an echte Slack-User – nicht an den Test-Channel.</p>
			<ul class="list-disc list-inside text-sm mt-2 space-y-1">
				<li>{confirmSummary.good} sichere Treffer</li>
				<li>{confirmSummary.weak} unsichere Treffer</li>
				<li>{confirmSummary.poor} ohne guten Treffer</li>
				{#if confirmSummary.picked}<li>{confirmSummary.picked} von Hand gewählt</li>{/if}
				<li>{confirmSummary.empty} mit leerem Zeitplan</li>
			</ul>
			{#if confirmSummary.poor > 0}
				<div class="alert alert-warning mt-3">
					Es gibt Empfänger ohne guten Namens-Treffer. Bitte oben prüfen – diese könnten an die falsche Person gehen.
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
					Senden bestätigen
				</button>
			</div>
		</div>
		<button class="modal-backdrop" onclick={() => (showConfirmModal = false)} aria-label="Schließen"></button>
	</div>
{/if}
