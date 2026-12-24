<script lang="ts">
	import { setImpersonating } from '#lib/api/client.ts';
	import { fetchGroups, fetchLocations, fetchPeople } from '#lib/api/places.ts';
	import { setContext, untrack } from 'svelte';
	import { online } from 'svelte/reactivity/window';
	import { forgetOthers, forgetPlan } from '#lib/offline.ts';
	import { goto } from '$app/navigation';
	import { page } from '$app/state';
	import { client } from '#lib/api/rumbleClient/client.ts';
	import { liveReload } from '#lib/api/live.ts';
	import AiAccess from '#lib/components/AiAccess.svelte';
	import AppSidebar from '#lib/components/AppSidebar.svelte';
	import BottomNav from '#lib/components/BottomNav.svelte';
	import EventManager from '#lib/components/EventManager.svelte';
	import GlobalSearch from '#lib/components/GlobalSearch.svelte';
	import GroupsManager from '#lib/components/GroupsManager.svelte';
	import DrinksManager from '#lib/components/DrinksManager.svelte';
	import ImpersonationBar from '#lib/components/ImpersonationBar.svelte';
	import ImportExport from '#lib/components/ImportExport.svelte';
	import Lagebild from '#lib/components/Lagebild.svelte';
	import LocationsManager from '#lib/components/LocationsManager.svelte';
	import MyDrinks from '#lib/components/MyDrinks.svelte';
	import MyPlan from '#lib/components/MyPlan.svelte';
	import PageHead from '#lib/components/PageHead.svelte';
	import PeopleManager from '#lib/components/PeopleManager.svelte';
	import RolesManager from '#lib/components/RolesManager.svelte';
	import ScheduleEditor from '#lib/components/ScheduleEditor.svelte';
	import SlackSend from '#lib/components/SlackSend.svelte';
	import type { FilterKind } from '#lib/filter.ts';
	import { can, canSomewhere, isStaff, type Permission } from '#lib/permissions.ts';
	import { leavePanel } from '#lib/utils/panel.ts';
	import { navigate, paramId } from '#lib/utils/url.svelte.ts';
	import {
		eventLabel,
		workspaceOf,
		type Event,
		type Group,
		type Location,
		type Person,
		type View
	} from '#lib/types.ts';
	import type { PageData } from './$types';

	let { data }: { data: PageData } = $props();
	$effect.pre(() => void setImpersonating(data.impersonated));
	// Als andere Person liegt kein Plan auf dem Gerät, auch nicht der eigene: Sonst käme bei schlechtem Netz der.
	$effect(() => {
		if (data.impersonated) forgetPlan();
		else forgetOthers(data.email);
	});

	// Berechtigungen hängen am Login und ändern sich während der Sitzung nicht.
	// svelte-ignore state_referenced_locally
	const access = data.access;
	const staff = isStaff(access);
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
	// Ansicht im Pfad (/ablauf, /personen, ...), der Rest in den Parametern, siehe #lib/utils/url.svelte.
	// Ohne Pfad: Orga-Team startet im Ablaufplan, alle anderen sehen nur „Mein Plan“.
	const view = $derived<View>(
		(page.params.view as View | undefined) ?? (staff ? 'ablauf' : 'plan')
	);
	// Ansichten für die eigene Person: Sie zeigen die eigenen Veranstaltungen und gehen ohne Rolle.
	const own = $derived(view === 'plan' || view === 'meine-getraenke');
	// Namen als Links (FilterLink): Personen und Orte in den Ablaufplan, Fahrzeuge ins Lagebild
	setContext(
		'filter-links',
		(kind: FilterKind) => !own && allowed(kind === 'f' ? 'shuttles.read' : 'schedule.read')
	);
	// Kommen aus „Mein Plan“ (MyPlan) und „Meine Getränke“ (MyDrinks).
	let myEvents = $state<Event[]>([]);
	let myEventId = $state<number | null>(null);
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

	// online: Was ohne Netz nicht geladen werden konnte, kommt mit der Verbindung
	$effect(() => {
		selectedEventId;
		if (staff && online.current !== false) {
			loadPeople();
			loadLocations();
			loadGroups();
		}
	});

	$effect(() => {
		if (staff && !eventsLoaded && online.current !== false) loadEvents();
	});

	// ---- Navigation -------------------------------------------------------
	// Die vorgewählte Veranstaltung gehört in die URL. Nicht in den eigenen Ansichten: dort zählen die eigenen.
	$effect(() => {
		if (!own && eventsLoaded && selectedEventId && selectedEventId !== urlEvent)
			navigate({ event: selectedEventId }, true);
	});

	// Welche Ansicht wofür welche Berechtigung braucht - die meisten pro gewählter Veranstaltung.
	const visibleViews = $derived.by(() => {
		const views: View[] = ['plan', 'meine-getraenke'];
		if (allowed('schedule.read')) views.push('ablauf');
		if (allowed('shuttles.read')) views.push('lage');
		if (allowed('people.read')) views.push('personen');
		if (allowed('groups.read')) views.push('gruppen');
		if (allowed('locations.read')) views.push('orte');
		if (allowed('drinks.manage')) views.push('getraenke');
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
		const target = visibleViews.find((v) => v !== 'plan' && v !== 'meine-getraenke') ?? 'plan';
		goto(`/${target}${page.url.search}`, { replace: true, reset: false });
	});
	const roleLabel = access.globalAdmin ? 'Global Admin' : staff ? 'Orga-Team' : 'Teammitglied';
	let navOpen = $state(false);

	// Suche über alles (Strg + K) in der gewählten Veranstaltung
	const searchEvent = $derived(
		(['schedule.read', 'people.read', 'groups.read', 'locations.read'] as const).some(allowed)
			? events.find((e) => e.id === selectedEventId)
			: undefined
	);
	let searching = $state(false);
	function openSearch() {
		navOpen = false;
		searching = true;
	}

	$effect(() => {
		view;
		navOpen = false;
	});

	// ---- Live: Ablaufplan und Lagebild laden nach jeder Änderung neu („Mein Plan“ selbst) ----
	let live = $state(false);
	const liveView = $derived(['ablauf', 'lage'].includes(view) ? view : null);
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
		return untrack(() => liveReload(refreshEvent, (on) => (live = on)));
	});

	// In den eigenen Ansichten wählt die Seitenleiste unter den eigenen Veranstaltungen, sonst unter allen.
	const sidebarEvents = $derived(own ? myEvents : events);
	const sidebarEventId = $derived(own ? myEventId : selectedEventId);
	async function selectEvent(id: number) {
		if (!(await leavePanel())) return;
		navOpen = false;
		navigate({ event: id, tag: null, offen: null, filter: null, rechts: null });
	}

	// Akzentfarbe und Logo folgen der gerade angezeigten Veranstaltung (siehe app.css):
	// in den eigenen Ansichten der eigenen, sonst der in der Seitenleiste gewählten. Ohne Auswahl: DMUN.
	const shownEvent = $derived(
		own ? myEvents.find((e) => e.id === myEventId) : events.find((e) => e.id === selectedEventId)
	);
	const project = $derived(shownEvent?.project ?? 'dmun');
	// Älterer Jahrgang eines Projekts, für das es schon einen neueren gibt – nur ein Hinweis, kein Schreibschutz.
	const isArchived = $derived(
		!!shownEvent &&
			(own ? myEvents : events).some(
				(e) => e.project === shownEvent.project && e.year > shownEvent.year
			)
	);
	$effect(() => {
		document.documentElement.dataset.project = project;
	});
</script>

<!-- Offene Navigation auf dem Handy: Esc schließt sie (der Hintergrund ist nur für Maus und Touch). -->
<svelte:window
	onkeydown={(e) => {
		if (e.key === 'Escape' && navOpen) navOpen = false;
		if ((e.ctrlKey || e.metaKey) && !e.shiftKey && !e.altKey && e.key.toLowerCase() === 'k') {
			if (!searchEvent) return;
			// Auch bei offener Rückfrage nicht die Adresszeile des Browsers
			e.preventDefault();
			if (!document.querySelector('.modal-open, dialog[open]')) openSearch();
		}
	}}
/>

{#if data.impersonated}<ImpersonationBar email={data.email} />{/if}
<div class="drawer lg:drawer-open">
	<input id="app-drawer" type="checkbox" class="drawer-toggle" bind:checked={navOpen} />

	<div class="drawer-content bg-base-100 flex min-h-screen min-w-0 flex-col">
		<div data-theme="dark" class="navbar bg-base-100 text-base-content lg:hidden">
			<label for="app-drawer" class="btn btn-square btn-ghost" aria-label="Navigation öffnen">
				<i class="ph-bold ph-list" aria-hidden="true"></i>
			</label>
			<span class="flex-1 px-2 font-bold">TMK-Bot</span>
			{#if searchEvent}<button
					type="button"
					class="btn btn-square btn-ghost"
					onclick={openSearch}
					aria-label="Suchen"
				>
					<i class="ph-bold ph-magnifying-glass" aria-hidden="true"></i>
				</button>{/if}
		</div>

		<main
			class="mx-auto flex w-full max-w-[100rem] flex-1 flex-col gap-4 px-4 pt-4 pb-12 sm:gap-6 sm:px-8 sm:pt-6 lg:px-10 lg:pt-8"
		>
			{#if isArchived && shownEvent}
				<p role="status" class="bg-base-200 flex items-center gap-3 px-4 py-2.5 text-sm">
					<i class="ph-duotone ph-archive" aria-hidden="true"></i>
					<span>
						Du siehst <strong>{eventLabel(shownEvent)}</strong> aus dem Archiv. Es gibt schon einen neueren
						Jahrgang.
					</span>
				</p>
			{/if}

			{#if online.current === false && view !== 'plan'}
				<p role="status" class="bg-base-200 flex items-center gap-3 px-4 py-2.5 text-sm">
					<i class="ph-duotone ph-wifi-slash text-lg" aria-hidden="true"></i>
					<span>
						<strong>Keine Verbindung.</strong> Ohne Netz gibt es nur
						<a class="link" href="/plan">Mein Plan</a>, zum Lesen.
					</span>
				</p>
			{/if}

			{#if view === 'plan'}
				<MyPlan
					email={data.email}
					offline={!data.impersonated}
					bind:events={myEvents}
					bind:eventId={myEventId}
				/>
			{:else if view === 'meine-getraenke'}
				<MyDrinks email={data.email} bind:events={myEvents} bind:eventId={myEventId} />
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
						canAddVehicle={allowed('shuttles.edit')}
						canSend={allowed('slack.send_live')}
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
					canEditGroups={allowed('groups.edit')}
					canSlack={allowed('slack.send_test')}
					canSeePlan={allowed('people.plan')}
					canImpersonate={data.canImpersonate}
					workspace={workspaceOf(events.find((e) => e.id === selectedEventId)?.project ?? 'dmun')}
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
			{:else if view === 'versand' && selectedEventId}
				{#key selectedEventId}
					<SlackSend
						eventId={selectedEventId}
						{project}
						canSendLive={allowed('slack.send_live')}
						canOpen={{ ablauf: allowed('schedule.read'), personen: allowed('people.read') }}
					/>
				{/key}
			{:else if view === 'daten'}
				<PageHead
					help="daten"
					title="Veranstaltungen & Daten"
					text="Veranstaltungen verwalten, Masterpläne importieren und exportieren."
				/>
				{#if events.some((e) => can(access, 'events.manage', e.id)) || can(access, 'events.manage')}
					<EventManager
						{events}
						bind:selectedId={
							() => selectedEventId,
							(id) => navigate({ event: id, tag: null, offen: null, filter: null, rechts: null })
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
			{:else if view === 'getraenke'}
				<DrinksManager eventId={selectedEventId} />
			{:else if view === 'rollen'}
				<RolesManager {access} {events} />
			{:else if view === 'ki-zugang'}
				<AiAccess {access} event={events.find((e) => e.id === selectedEventId) ?? null} />
			{/if}
		</main>
		<BottomNav {view} {visibleViews} />
	</div>

	<div class="drawer-side z-30">
		<label for="app-drawer" aria-hidden="true" class="drawer-overlay"></label>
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
			onSearch={searchEvent && openSearch}
		/>
	</div>
</div>

{#if searching && searchEvent}
	<GlobalSearch
		eventId={searchEvent.id}
		eventName={eventLabel(searchEvent)}
		{people}
		{groups}
		{locations}
		{allowed}
		onClose={() => (searching = false)}
	/>
{/if}
