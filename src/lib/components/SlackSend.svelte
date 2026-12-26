<script lang="ts">
	// Slack-Versand: Nachrichten eines Tages erstellen, prüfen und an Test-Channel oder Personen schicken.
	import { untrack } from 'svelte';
	import { toast } from 'svelte-sonner';
	import { ask, change } from '#lib/api/raw.ts';
	import { client } from '#lib/api/rumbleClient/client.ts';
	import { fetchDays } from '#lib/api/schedule.ts';
	import { errorMessage } from '#lib/api/call.ts';
	import { matchQuality } from '#lib/matching.ts';
	import type { SendCheck } from '#lib/sendChecks.ts';
	import { formatDayShort } from '#lib/utils/dates.ts';
	import { navigate, useDay } from '#lib/utils/url.svelte.ts';
	import {
		WORKSPACES,
		workspaceOf,
		type MessageEntry,
		type Project,
		type ScheduleDay,
		type SlackStatus,
		type SlackUser,
		type Workspace
	} from '#lib/types.ts';
	import MascotNote from './MascotNote.svelte';
	import PersonSelect from './PersonSelect.svelte';
	import DayTabs from './DayTabs.svelte';
	import Menu from './Menu.svelte';
	import PageHead from './PageHead.svelte';
	import Segmented from './Segmented.svelte';

	let {
		eventId,
		project,
		canSendLive,
		canOpen
	}: {
		eventId: number;
		project: Project;
		canSendLive: boolean;
		// Links der Checkliste nur, wohin man auch darf
		canOpen: Record<SendCheck['view'], boolean>;
	} = $props();

	// ---- Verbindung -----------------------------------------------------------
	// Der Workspace folgt dem Projekt der Veranstaltung; von Hand gewählt gilt er nur, bis die
	// Veranstaltung wechselt (die Seite baut diese Ansicht dann neu), und wird bei jeder Anfrage mitgeschickt.
	let status = $state<SlackStatus | null>(null);
	let users = $state<SlackUser[]>([]);
	let refreshing = $state(false);
	let workspaceOverride = $state<Workspace | null>(null);
	const workspace = $derived<Workspace>(workspaceOverride ?? workspaceOf(project));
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
		if (ws === workspace) users = rows.toSorted((a, b) => a.label.localeCompare(b.label, 'de'));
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
		status = null;
		refreshStatus();
		loadUsers();
	});

	let days = $state.raw<ScheduleDay[]>([]);
	$effect(() => {
		const id = eventId;
		fetchDays(id).then((d) => {
			if (id === eventId) days = d;
		});
	});
	const sendChosen = useDay(() => days);
	const selectedDayId = $derived(sendChosen.id);
	// ---- Checkliste: was an diesem Tag noch offen ist -------------------------
	let checks = $state.raw<SendCheck[] | null>(null);
	async function loadChecks() {
		const dayId = selectedDayId;
		if (!dayId) return;
		const rows = await ask<SendCheck[]>('sendChecks', { dayId }).catch(() => null);
		if (dayId === selectedDayId) checks = rows;
	}
	$effect(() => {
		selectedDayId;
		untrack(() => {
			checks = null;
			loadChecks();
		});
	});
	const NAMES = 6;
	const shorten = (list: string[]) =>
		list.length > NAMES
			? `${list.slice(0, NAMES - 1).join(', ')} und ${list.length - NAMES + 1} weitere`
			: list.join(', ');
	const urgentChecks = $derived((checks ?? []).filter((c) => c.urgent));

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
		loadChecks();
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
			// Nur hier: beim Neuerstellen für denselben Tag bleibt, wer von Hand an- oder abgewählt ist.
			picks = {};
			includes = {};
			sendStatus = null;
			reviewFilter = 'all';
			if (autoBuildDay != null && autoBuildDay === selectedDayId) {
				autoBuildDay = null;
				build();
			}
		});
	});

	// ---- Veraltete Pläne: seit dem letzten echten Versand geändert -------------
	let outdated = $state<{ dayId: number; count: number }[]>([]);
	let autoBuildDay = $state<number | null>(null);
	async function loadOutdated() {
		const id = eventId;
		try {
			const rows = await ask<{ dayId: number; count: number }[]>('outdatedPlans', { eventId: id });
			if (id === eventId) outdated = rows;
		} catch {
			outdated = [];
		}
	}
	$effect(() => {
		eventId;
		untrack(loadOutdated);
	});
	// Ein Klick: Tag wählen, „Nur Änderungen“ an die Personen, Liste erstellen. Senden bleibt ein eigener Schritt.
	function showChanges(dayId: number) {
		changesOnly = true;
		if (canSendLive) testMode = false;
		if (dayId === selectedDayId) build();
		else {
			autoBuildDay = dayId;
			navigate({ tag: dayId });
		}
	}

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

	// Von Hand gewähltes Konto gleich an der Person speichern: es gilt dann auch bei jedem
	// späteren Versand, statt neu zu raten.
	async function pickSlack(entry: MessageEntry, label: string) {
		picks[entry.personId] = label;
		const user = users.find((u) => u.label === label);
		// Auch den Vorschlag selbst zu bestätigen zählt, nur ein schon gespeichertes Konto nicht.
		if (!user || (entry.matchedBy === 'saved' && user.id === entry.slackId)) return;
		try {
			await change('setPersonSlack', {
				eventId,
				personId: entry.personId,
				workspace,
				slackId: user.id
			});
			includes[entry.personId] = true;
			Object.assign(entry, {
				slackId: user.id,
				nameSlack: user.label,
				matchedBy: 'saved',
				matchQuality: 'good'
			} satisfies Partial<MessageEntry>);
			if (picks[entry.personId] === label) delete picks[entry.personId];
			toast.success(`Slack-Konto für ${entry.personName} gespeichert.`);
		} catch (e) {
			toast.error(errorMessage(e));
		}
	}

	// Gespeichertes Konto lösen: danach wird wieder über E-Mail oder Namen gesucht.
	async function releaseSlack(entry: MessageEntry) {
		try {
			await change('setPersonSlack', { eventId, personId: entry.personId, workspace });
			delete picks[entry.personId];
			delete includes[entry.personId];
			toast.success(`Gespeichertes Slack-Konto von ${entry.personName} entfernt.`);
			await build();
		} catch (e) {
			toast.error(errorMessage(e));
		}
	}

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
			plan: entry.plan,
			confirmed: picks[entry.personId] != null || entry.matchQuality === 'good'
		}));
		const test = testMode || !canSendLive;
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
		loadOutdated();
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

	// Slack-Versand braucht einen Tag; die Tage kommen hier direkt, ohne den Editor.
	const sendDay = $derived(days.find((d) => d.id === selectedDayId) ?? null);
	// Tage im Planungsmodus gehen nur an den Test-Channel; der Server prüft dasselbe.
	const liveAllowed = $derived(canSendLive && !sendDay?.planning);
	$effect(() => {
		if (!liveAllowed) testMode = true;
	});
</script>

<PageHead
	help="versand"
	title="Slack-Versand"
	text="Jede Person bekommt ihren Tag als Direktnachricht. Schick zuerst alles an den Test-Channel."
>
	<!-- Name beginnt mit dem sichtbaren Text, damit Sprachsteuerung ihn findet. -->
	<Menu
		label="{workspace}{status && !status.connected ? ' nicht verbunden' : ''}, Slack-Verbindung"
	>
		{#snippet trigger()}
			{#if !status || refreshing}<span class="loading loading-spinner loading-xs"
				></span>{:else}<span
					class="size-2.5 rounded-full {status.connected ? 'bg-success' : 'bg-error'}"
					aria-hidden="true"
				></span>{/if}
			{workspace}{status && !status.connected ? ' nicht verbunden' : ''}
			<i class="ph-bold ph-caret-down text-xs" aria-hidden="true"></i>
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
					onclick={() => (workspaceOverride = ws)}
				>
					{ws}{#if ws === workspace}<i class="ph-bold ph-check ml-auto" aria-hidden="true"></i>{/if}
				</button>
			</li>
		{/each}
	</Menu>
</PageHead>

{#if !days.length}
	<p class="bg-base-200 p-6">Noch keine Tage. Lege sie zuerst im Ablaufplan an.</p>
{:else}
	{#if outdated.length}
		<section
			class="border-caution bg-base-100 flex flex-col gap-2 border-l-4 py-2 pl-4"
			aria-label="Veraltete Pläne"
		>
			{#each outdated as o (o.dayId)}
				{@const day = days.find((d) => d.id === o.dayId)}
				{#if day}
					<p class="flex flex-wrap items-center gap-x-3 gap-y-1 text-sm">
						<span>
							<strong>{day.label}{day.date ? `, ${formatDayShort(day.date)}` : ''}:</strong>
							{o.count}
							{o.count === 1 ? 'Person hat' : 'Personen haben'} einen veralteten Plan, seit dem letzten
							Versand hat sich etwas geändert.
						</span>
						<button
							class="btn btn-sm btn-outline"
							onclick={() => showChanges(o.dayId)}
							disabled={building || sending}
						>
							Änderungen erstellen
						</button>
					</p>
				{/if}
			{/each}
		</section>
	{/if}
	<section class="flex flex-col gap-4" aria-label="Nachrichten erstellen" data-tour="erstellen">
		<DayTabs {days} bind:selectedId={() => selectedDayId, (id) => navigate({ tag: id })} />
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
					Verglichen mit dem letzten {testMode ? 'Versand an den Test-Channel' : 'echten Versand'}.
					Wer noch nie etwas bekommen hat, bekommt den ganzen Tag.
				{:else}
					Es geht noch nichts raus: Du prüfst zuerst die fertigen Nachrichten.
				{/if}
			</p>
		</div>
	</section>

	{#if checks}
		<section aria-label="Vor dem Versand" data-tour="checkliste">
			{#if !checks.length}
				<p class="flex items-center gap-2 text-sm">
					<i class="ph-fill ph-check-circle text-success text-lg" aria-hidden="true"></i>
					Der Tag ist bereit: keine Warnungen, alle eingeteilt und mit E-Mail oder Slack-Konto.
				</p>
			{:else}
				<!-- Mit fertigen Nachrichten eingeklappt, dann geht es um die Zuordnung -->
				<details class="group/checks" open={!messages}>
					<summary
						class="flex min-h-9 w-fit cursor-pointer list-none items-center gap-2 font-bold [&::-webkit-details-marker]:hidden"
					>
						<i
							class="ph-bold ph-caret-right w-3 text-[0.6rem] transition-transform group-open/checks:rotate-90 motion-reduce:transition-none"
							aria-hidden="true"
						></i>
						Vor dem Versand prüfen
						<span class="text-base-content/70 font-normal tabular-nums">{checks.length}</span>
					</summary>
					<ul class="border-base-300/70 mt-1 border-t">
						{#each checks as c (c.id)}
							<li
								class="border-base-300/70 grid grid-cols-[1.25rem_minmax(0,1fr)_auto] items-start gap-x-3 border-b py-2.5 text-sm"
							>
								<i
									role="img"
									class="mt-0.5 text-lg leading-none {c.urgent
										? 'ph-fill ph-warning text-caution'
										: 'ph-duotone ph-info opacity-70'}"
									aria-label={c.urgent ? 'Wichtig' : 'Bitte prüfen'}
								></i>
								<span class="min-w-0">
									<span class={c.urgent ? 'font-bold' : 'font-medium'}>{c.title}</span>
									{#if c.details.length}<span class="text-base-content/75 block break-words">
											{shorten(c.details)}
										</span>{/if}
								</span>
								{#if canOpen[c.view]}<a
										class="btn btn-ghost btn-xs"
										aria-label="{c.title}: ansehen"
										href="/{c.view}?event={eventId}&tag={selectedDayId}"
									>
										Ansehen
									</a>{/if}
							</li>
						{/each}
					</ul>
				</details>
			{/if}
		</section>
	{/if}

	{#if !messages && !building}
		<!-- Noch keine Liste: zeigt, wer verschickt (Agenda, Ping bringt nur die Fahrt-Nachrichten). -->
		<div class="flex max-w-prose items-center gap-6">
			<img src="/maskottchen/uebergabe.webp" alt="" class="w-56 shrink-0 max-sm:hidden" />
			<p class="text-base-content/70 text-sm">
				In Slack kommen die Tagespläne von <strong class="text-base-content">
					Agenda (TMK-Bot)
				</strong>. Nachrichten zu Fahrten und Erinnerungen bringt Ping (TMK-Bot), eingestellt im
				Lagebild.
			</p>
		</div>
	{:else if messages && !messages.length}
		{#if changesOnly}
			<MascotNote who="ping" quip="Nichts zuzustellen. Dann lüfte ich so lange die Flügel.">
				Seit dem letzten Versand hat sich an diesem Tag nichts geändert.
			</MascotNote>
		{:else}
			<p class="bg-base-200 p-6">Für diesen Tag gibt es keine Nachrichten.</p>
		{/if}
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
						<details class="min-w-0 flex-1 py-3">
							<summary
								class="grid cursor-pointer list-none items-baseline gap-x-6 sm:grid-cols-[minmax(0,1fr)_minmax(0,1fr)_minmax(0,1.2fr)_1rem] {on
									? ''
									: 'opacity-55'}"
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
											{entry.matchedBy === 'saved'
												? 'Gespeichert'
												: entry.matchedBy === 'email'
													? 'Über die E-Mail'
													: 'Sicher über den Namen'}
										</span>
									{:else if entry.matchQuality === 'weak'}
										<span class="text-caution font-bold">
											Unsicher, {entry.matchedBy === 'name' &&
											matchQuality(entry.matchScore) === 'good'
												? 'mehrere Konten heißen so'
												: `${Math.round(entry.matchScore * 100)} % ähnlich`}
										</span>
									{:else}
										<span class="text-danger font-bold">
											Kaum ähnlich, {Math.round(entry.matchScore * 100)} %
										</span>
									{/if}
									{#if isEmpty(entry)}<span class="text-caution">Leerer Tag</span>{/if}
									{#if entry.kind === 'changes'}<span>
											Änderung
										</span>{:else if entry.kind === 'new'}<span>Erster Versand</span>{/if}
								</span>
								<i
									class="ph-bold ph-caret-down text-xs opacity-60 max-sm:!hidden"
									aria-hidden="true"
								></i>
							</summary>
							<div class="grid gap-4 pt-4 pr-3 lg:grid-cols-[minmax(0,1fr)_minmax(0,2fr)]">
								<div class="flex flex-col gap-1">
									<label class="text-sm font-bold" for="slack-{entry.personId}">Slack-Konto</label>
									<PersonSelect
										id="slack-{entry.personId}"
										placeholder="Konto wählen"
										people={users.map((u) => ({ id: u.id, name: u.label }))}
										value={slackIdOf(entry)}
										onpick={(id) => pickSlack(entry, users.find((u) => u.id === id)!.label)}
									/>
									{#if entry.matchedBy === 'saved' || (picked && slackIdOf(entry))}
										<p class="text-base-content/70 text-sm">
											Gespeichert, gilt auch bei jedem weiteren Versand.
											{#if entry.matchedBy === 'saved' && !picked}
												<button class="link" onclick={() => releaseSlack(entry)}>Entfernen</button>
											{/if}
										</p>
									{/if}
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
			class="sticky bottom-16 z-20 lg:bottom-0 -mx-2 flex flex-wrap items-center gap-x-5 gap-y-3 border-t-4 px-4 py-3 shadow-[0_-6px_16px_-12px_rgb(0_0_0/0.5)] {testMode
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
				{:else if !canSendLive}
					Für den echten Versand fehlt dir die Berechtigung.
				{:else if testMode}
					Alle Nachrichten landen im Test-Channel von {workspace}, niemand wird angeschrieben.
				{:else}
					<strong> Die Nachrichten gehen wirklich an die Personen. </strong>{#if sendDay}{' '}Tag: {sendDay.label}{sendDay.date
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
						class="ph-duotone ph-paper-plane-tilt"
						aria-hidden="true"
					></i>{/if}
				{sendCount === 1 ? '1 Nachricht' : `${sendCount} Nachrichten`}
				{testMode ? 'testen' : 'senden…'}
			</button>
		</section>
	{/if}
{/if}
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
			{#if urgentChecks.length}
				<p class="mt-3 text-sm">
					<i class="ph-fill ph-warning text-caution" aria-hidden="true"></i>
					<strong>Am Tag noch offen:</strong>
					{urgentChecks.map((c) => c.title).join(', ')}.
				</p>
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
