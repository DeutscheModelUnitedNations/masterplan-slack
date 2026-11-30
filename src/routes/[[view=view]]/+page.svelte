<script lang="ts">
	import { onMount, untrack } from 'svelte';
	import ConferenceManager from '$lib/components/ConferenceManager.svelte';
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
	import { can, canSomewhere, isStaff, type Permission } from '$lib/permissions';
	import { pickInitialDay } from '$lib/utils/dates';
	import { BRANDS, WORKSPACES, type Conference, type Group, type Location, type MessageEntry, type Person, type ScheduleDay, type ScheduleItem, type SlackStatus, type SlackUser, type View, type Workspace } from '$lib/types';
	import type { PageData } from './$types';

	let { data }: { data: PageData } = $props();

	// Berechtigungen hängen am Login und ändern sich während der Sitzung nicht.
	// svelte-ignore state_referenced_locally
	const access = data.access;
	const staff = isStaff(access);
	const slackAllowed = canSomewhere(access, 'slack.send_test');
	// Berechtigung für die gerade gewählte Veranstaltung.
	const allowed = (perm: Permission) => can(access, perm, selectedConferenceId);

	async function postJSON<T>(url: string, body: unknown): Promise<T> {
		const res = await fetch(url, {
			method: 'POST',
			headers: { 'content-type': 'application/json' },
			body: JSON.stringify(body)
		});
		if (!res.ok) {
			const err = await res.json().catch(() => ({ message: 'Es ist ein Fehler aufgetreten.' }));
			throw new Error(err.message ?? 'Es ist ein Fehler aufgetreten.');
		}
		return res.json();
	}

	// ---- Schritt 1: Verbindung -------------------------------------------
	let status = $state<SlackStatus | null>(null);
	let users = $state<SlackUser[]>([]);
	let refreshing = $state(false);
	let showWorkspaceModal = $state(false);

	async function refreshStatus() {
		const res = await fetch('/api/status');
		const data = await res.json();
		status = data.status;
	}


	async function loadUsers() {
		const res = await fetch('/api/slack/users');
		const data = await res.json();
		users = data.users;
	}

	async function changeWorkspace(ws: Workspace) {
		showWorkspaceModal = false;
		const data = await postJSON<{ status: SlackStatus }>('/api/workspace', { workspace: ws });
		status = data.status;
		await loadUsers();
	}

	async function refreshSlack() {
		refreshing = true;
		const res = await fetch('/api/slack/refresh', { method: 'POST' });
		const data = await res.json();
		status = data.status;
		await loadUsers();
		refreshing = false;
	}

	// ---- Konferenz + Personen/Locations/Gruppen (nur Admins) -----------------
	let conferences = $state<Conference[]>([]);
	let selectedConferenceId = $state<number | null>(null);
	let conferencesLoaded = $state(false);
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

	async function loadConferences() {
		const res = await fetch('/api/conferences');
		const data = await res.json();
		conferences = data.conferences;
		conferencesLoaded = true;
		// Aus der URL vorgewählt, aber nur, wenn man die Veranstaltung auch sehen darf.
		if (!conferences.some((c) => c.id === selectedConferenceId)) selectedConferenceId = conferences[0]?.id ?? null;
	}

	async function loadPeople() {
		if (!selectedConferenceId) {
			people = [];
			return;
		}
		const res = await fetch(`/api/people?conferenceId=${selectedConferenceId}`);
		people = res.ok ? (await res.json()).people : [];
	}

	async function loadLocations() {
		if (!selectedConferenceId) {
			locations = [];
			return;
		}
		const res = await fetch(`/api/locations?conferenceId=${selectedConferenceId}`);
		locations = res.ok ? (await res.json()).locations : [];
	}

	async function loadGroups() {
		if (!selectedConferenceId) {
			groups = [];
			return;
		}
		const res = await fetch(`/api/groups?conferenceId=${selectedConferenceId}`);
		groups = res.ok ? (await res.json()).groups : [];
	}

	$effect(() => {
		selectedConferenceId;
		if (staff) {
			loadPeople();
			loadLocations();
			loadGroups();
		}
	});

	onMount(() => {
		if (staff) {
			loadConferences();
			if (slackAllowed) {
				refreshStatus();
				loadUsers();
			}
		} else {
			loadMySchedule();
		}
	});

	// ---- Schritt 3: Nachrichten erstellen & pruefen --------------------------
	let messages = $state<MessageEntry[] | null>(null);
	let picks = $state<Record<number, string>>({});
	let includes = $state<Record<number, boolean>>({});
	let building = $state(false);

	async function build() {
		if (!selectedDayId) return;
		building = true;
		try {
			const data = await postJSON<{ messages: MessageEntry[] }>('/api/schedule/build', {
				dayId: selectedDayId
			});
			messages = data.messages;
			picks = {};
			includes = {};
		} finally {
			building = false;
		}
	}

	function recipientOf(i: number, entry: MessageEntry) {
		return picks[i] ?? entry.nameSlack ?? '';
	}

	function includedOf(i: number, entry: MessageEntry) {
		return includes[i] ?? entry.include;
	}

	let hasEmpty = $derived((messages ?? []).some((e) => e.nItems === 0));

	function excludeEmpty() {
		(messages ?? []).forEach((e, i) => {
			if (e.nItems === 0) includes[i] = false;
		});
	}

	function includedEntries() {
		return (messages ?? []).map((entry, i) => ({ entry, i })).filter(({ entry, i }) => includedOf(i, entry));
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
			good: included.filter((x) => x.entry.matchQuality === 'good').length,
			weak: included.filter((x) => x.entry.matchQuality === 'weak').length,
			poor: included.filter((x) => x.entry.matchQuality === 'poor').length,
			empty: included.filter((x) => x.entry.nItems === 0).length
		};
	});

	async function doSend() {
		const entries = includedEntries().map(({ entry, i }) => ({
			recipient: recipientOf(i, entry),
			text: messageText(entry)
		}));
		sending = true;
		try {
			const data = await postJSON<{ message: string }>('/api/slack/send', {
				entries,
				test: testMode || !allowed('slack.send_live'),
				conferenceId: selectedConferenceId
			});
			sendStatus = data.message;
		} catch (e) {
			sendStatus = e instanceof Error ? e.message : 'Versand fehlgeschlagen.';
		} finally {
			sending = false;
		}
	}

	function clickSend() {
		if (testMode) {
			doSend();
		} else {
			showConfirmModal = true;
		}
	}

	// ---- Nicht-Admin: nur der eigene Zeitplan ---------------------------------
	let myMatch = $state<{ name: string; conferenceId: number; conferenceName: string } | null>(null);
	// Alle Konferenzen, in denen die Login-E-Mail explizit hinterlegt ist - neueste zuerst.
	let myConferences = $state<Conference[]>([]);
	let myDays = $state<{ day: ScheduleDay; items: ScheduleItem[] }[]>([]);
	let myLoaded = $state(false);
	let myDayId = $state<number | null>(null);
	let mySelected = $derived(myDays.find((d) => d.day.id === myDayId) ?? null);

	async function loadMySchedule(conferenceId?: number) {
		const res = await fetch(`/api/schedule/mine${conferenceId ? `?conferenceId=${conferenceId}` : ''}`);
		const data = await res.json();
		myMatch = data.match;
		myConferences = data.conferences;
		myDays = data.days;
		myDayId = pickInitialDay(myDays.map((d) => d.day))?.id ?? null;
		myLoaded = true;
	}

	// ---- Navigation -------------------------------------------------------
	// Die Ansicht steht im Pfad (/ablauf, /personen, ...), die Veranstaltung in ?event=ID.
	// Ohne Pfad: Orga-Team startet im Ablaufplan, alle anderen sehen nur „Mein Plan“.
	const view = $derived<View>((page.params.view as View | undefined) ?? (staff ? 'ablauf' : 'plan'));
	const urlEvent = $derived(Number(page.url.searchParams.get('event')) || null);
	// URL -> Auswahl (geteilter Link, Zurück-Button) ...
	$effect(() => {
		if (urlEvent && urlEvent !== untrack(() => selectedConferenceId)) selectedConferenceId = urlEvent;
	});
	// ... und Auswahl -> URL. Ersetzt den Verlaufseintrag: Zurück springt zwischen Ansichten, nicht Veranstaltungen.
	$effect(() => {
		const id = selectedConferenceId;
		if (!id || id === untrack(() => urlEvent)) return;
		const url = new URL(untrack(() => page.url));
		url.searchParams.set('event', String(id));
		goto(url, { replaceState: true, keepFocus: true, noScroll: true });
	});

	// Welche Ansicht wofür welche Berechtigung braucht - die meisten pro gewählter Veranstaltung.
	const visibleViews = $derived.by(() => {
		const views: View[] = ['plan'];
		if (allowed('schedule.read')) views.push('ablauf');
		if (allowed('people.read')) views.push('personen');
		if (allowed('groups.read')) views.push('gruppen');
		if (allowed('locations.read')) views.push('orte');
		if (allowed('slack.send_test')) views.push('versand');
		if (allowed('conferences.manage') || allowed('data.import') || allowed('data.export')) views.push('daten');
		if (canSomewhere(access, 'roles.manage')) views.push('rollen');
		return views;
	});
	// Fällt die aktuelle Ansicht beim Veranstaltungswechsel weg, zurück zur ersten erlaubten.
	$effect(() => {
		if (staff && !conferencesLoaded) return;
		if (visibleViews.includes(view)) return;
		const target = visibleViews.find((v) => v !== 'plan') ?? 'plan';
		goto(`/${target}${page.url.search}`, { replaceState: true, keepFocus: true, noScroll: true });
	});
	const roleLabel = access.globalAdmin ? 'Global Admin' : staff ? 'Orga-Team' : 'Teammitglied';
	let navOpen = $state(false);

	const VIEW_TEXT: Record<View, { title: string; text: string }> = {
		plan: { title: 'Mein Plan', text: 'Dein eigener Ablauf – wann du wo sein musst und was zu tun ist.' },
		ablauf: { title: 'Ablaufplan', text: 'Der zentrale Masterplan. Jede Person bekommt daraus ihren eigenen Auszug.' },
		personen: { title: 'Personen', text: 'Wer im Team ist – mit Login-E-Mail, ohne die niemand den eigenen Plan sieht.' },
		gruppen: { title: 'Gruppen', text: 'Teams, die im Ablaufplan gemeinsam eingeteilt werden.' },
		orte: { title: 'Orte', text: 'Räume und Treffpunkte mit Kartenposition.' },
		versand: { title: 'Slack-Versand', text: 'Jede Person bekommt ihren Auszug als Direktnachricht. Zuerst immer an den Test-Channel.' },
		daten: { title: 'Konferenzen & Daten', text: 'Konferenzen anlegen und den Masterplan als .xlsx importieren oder exportieren.' },
		rollen: { title: 'Rollen', text: 'Berechtigungen zu Rollen bündeln und per E-Mail zuweisen – für alle Veranstaltungen oder eine.' }
	};

	$effect(() => {
		view;
		navOpen = false;
	});
	$effect(() => {
		if (view === 'plan' && !myLoaded) loadMySchedule();
	});

	// In „Mein Plan“ wählt die Seitenleiste unter den eigenen Konferenzen, sonst unter allen.
	const sidebarConferences = $derived(view === 'plan' ? myConferences : conferences);
	const sidebarConferenceId = $derived(view === 'plan' ? (myMatch?.conferenceId ?? null) : selectedConferenceId);
	function selectConference(id: number) {
		if (view === 'plan') loadMySchedule(id);
		else selectedConferenceId = id;
	}

	// Akzentfarbe und Logo folgen der gerade angezeigten Veranstaltung (siehe app.css):
	// in „Mein Plan“ der eigenen, sonst der in der Seitenleiste gewählten. Ohne Marke: DMUN.
	const shownConference = $derived(
		view === 'plan'
			? myConferences.find((c) => c.id === myMatch?.conferenceId)
			: conferences.find((c) => c.id === selectedConferenceId)
	);
	const brand = $derived(shownConference?.brand ?? 'dmun');
	// Älterer Jahrgang einer Marke, für die es schon einen neueren gibt – nur ein Hinweis, kein Schreibschutz.
	const isArchived = $derived(
		!!shownConference?.year &&
			(view === 'plan' ? myConferences : conferences).some(
				(c) => c.brand === shownConference.brand && (c.year ?? 0) > (shownConference.year ?? 0)
			)
	);
	$effect(() => {
		document.documentElement.dataset.brand = brand;
	});

	// Der Slack-Workspace folgt der Marke der gewählten Veranstaltung – nur beim Wechsel der
	// Veranstaltung, damit ein bewusst von Hand gewählter Workspace (z.B. MUNBB) stehen bleibt.
	$effect(() => {
		if (!slackAllowed) return;
		const ws = BRANDS.find((b) => b.id === conferences.find((c) => c.id === selectedConferenceId)?.brand)?.workspace;
		if (ws && untrack(() => status?.workspace) !== ws) changeWorkspace(ws);
	});

	// Slack-Versand braucht einen Tag; die Tage kommen hier direkt, ohne den Editor.
	let sendDays = $state<ScheduleDay[]>([]);
	$effect(() => {
		if (view !== 'versand' || !selectedConferenceId) return;
		fetch(`/api/schedule/days?conferenceId=${selectedConferenceId}`)
			.then((r) => r.json())
			.then((d) => {
				sendDays = d.days;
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
				{#if isArchived}
					<div role="status" class="bg-base-200 flex items-center gap-3 px-5 py-4 text-sm">
						<i class="fa-duotone fa-box-archive text-primary text-xl" aria-hidden="true"></i>
						<span><strong>Archiv · {shownConference?.name}</strong> – es gibt bereits einen neueren Jahrgang dieser Marke.</span>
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
					{#if myConferences.length <= 1}· {myMatch.conferenceName}{/if}
				</p>
				{#if myDays.length === 0}
					<p class="text-base-content/60">Noch keine Programmpunkte für dich eingetragen.</p>
				{/if}
				<NowPanel days={myDays} />
				<DayTabs days={myDays.map((d) => d.day)} bind:selectedId={myDayId} />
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
				<ScheduleEditor {people} {locations} {groups} conferenceId={selectedConferenceId} bind:selectedDayId refreshKey={scheduleRefreshKey} canEdit={allowed('schedule.edit')} />
			{:else if view === 'personen'}
				<PeopleManager {people} conferenceId={selectedConferenceId} canEdit={allowed('people.edit')} reload={loadPeople} />
			{:else if view === 'gruppen'}
				<GroupsManager {groups} {people} conferenceId={selectedConferenceId} canEdit={allowed('groups.edit')} reload={loadGroups} />
			{:else if view === 'orte'}
				<LocationsManager {locations} conferenceId={selectedConferenceId} canEdit={allowed('locations.edit')} reload={loadLocations} />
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
					{:else}
						<datalist id="slack-users">
							{#each users as u (u.id)}
								<option value={u.realName}></option>
							{/each}
						</datalist>
						<div class="flex flex-col gap-2">
							{#each messages as entry, i (entry.personName)}
								<div class="bg-base-200">
									<div class="flex flex-col gap-2 p-4">
										<div class="flex justify-between items-start flex-wrap gap-2">
											<div>
												<div class="font-semibold">{entry.personName}</div>
												<div class="text-sm text-base-content/60">
													Bester Treffer: {entry.nameSlack ?? '—'} · {Math.round(entry.matchScore * 100)}% Ähnlichkeit
												</div>
											</div>
											<div class="flex gap-1">
												{#if entry.matchQuality === 'good'}
													<span class="badge badge-primary">Sicher</span>
												{:else if entry.matchQuality === 'weak'}
													<span class="badge badge-warning">Unsicher</span>
												{:else}
													<span class="badge badge-error">Kein guter Treffer</span>
												{/if}
												{#if entry.nItems === 0}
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
													value={recipientOf(i, entry)}
													oninput={(e) => (picks[i] = (e.target as HTMLInputElement).value)}
												/>
											</fieldset>
											<label class="label cursor-pointer gap-2">
												<span class="label-text">Senden</span>
												<input
													type="checkbox"
													class="toggle toggle-primary"
													checked={includedOf(i, entry)}
													onchange={(e) => (includes[i] = (e.target as HTMLInputElement).checked)}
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
								<input type="checkbox" class="toggle" bind:checked={testMode} disabled={!allowed('slack.send_live')} />
								<span class="label-text">An Test-Channel senden (kein Versand an echte User)</span>
							</label>
							<p class="text-xs text-base-content/60">
								Test-Schalter zuerst ausschalten, um wirklich zu versenden.
							</p>
						</div>
						<button
							class="btn btn-primary btn-lg"
							onclick={clickSend}
							disabled={!messages || messages.length === 0 || sending}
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
				{#if allowed('conferences.manage') || can(access, 'conferences.manage')}
					<ConferenceManager
						{conferences}
						bind:selectedId={selectedConferenceId}
						canEdit={allowed('conferences.manage')}
						canCreate={can(access, 'conferences.manage')}
						reload={loadConferences}
					/>
				{/if}
				{#if allowed('data.import') || allowed('data.export')}
				<ImportExport
					conferenceId={selectedConferenceId}
					conferenceName={conferences.find((c) => c.id === selectedConferenceId)?.name ?? ''}
					{people}
					{groups}
					googleAccount={data.googleAccount}
					canImport={allowed('data.import')}
					canExport={allowed('data.export')}
					onImported={reloadAfterImport}
				/>
				{/if}
			{:else if view === 'rollen'}
				<RolesManager {access} {conferences} />
			{/if}
		</main>
	</div>

	<div class="drawer-side z-30">
		<label for="app-drawer" aria-label="Navigation schließen" class="drawer-overlay"></label>
		<AppSidebar
			{view}
			{brand}
			{visibleViews}
			{roleLabel}
			canCreateConference={can(access, 'conferences.manage')}
			canLogout={data.canLogout}
			email={data.email}
			conferences={sidebarConferences}
			selectedConferenceId={sidebarConferenceId}
			onSelectConference={selectConference}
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
