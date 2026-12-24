<!-- Das Team eines Jahrgangs: suchen, fehlende E-Mails finden, im Seitenpanel bearbeiten. -->
<script lang="ts">
	import { ask, change } from '#lib/api/raw.ts';
	import { client } from '#lib/api/rumbleClient/client.ts';
	import { act } from '#lib/api/call.ts';
	import type { Group, Person, Workspace } from '#lib/types.ts';
	import { toast } from 'svelte-sonner';
	import { expectedLocalPart, nameSimilarity } from '#lib/matching.ts';
	import { fromRow, presencesLabel, rowError, toRow, type PresenceRow } from '#lib/presence.ts';
	import { confirmDialog } from '#lib/utils/dialogs.svelte.ts';
	import { leavePanel } from '#lib/utils/panel.ts';
	import { navigate, param, useOpen } from '#lib/utils/url.svelte.ts';
	import MascotNote from './MascotNote.svelte';
	import History from './History.svelte';
	import MoreMenu from './MoreMenu.svelte';
	import ChoreOverview from './ChoreOverview.svelte';
	import type { Chore } from '#lib/chores.ts';
	import PageHead from './PageHead.svelte';
	import SortTh from './SortTh.svelte';
	import { sortRows, type Sort } from '#lib/sort.ts';
	import PeoplePicker from './PeoplePicker.svelte';
	import PersonSelect from './PersonSelect.svelte';
	import PresenceEditor from './PresenceEditor.svelte';
	import PresenceOverview from './PresenceOverview.svelte';
	import { fetchDays } from '#lib/api/schedule.ts';
	import type { ScheduleDay } from '#lib/types.ts';
	import Segmented from './Segmented.svelte';
	import SidePanel from './SidePanel.svelte';
	import SlackImport from './SlackImport.svelte';

	let {
		people,
		groups = [],
		eventId,
		canEdit,
		canEditGroups = false,
		canSlack = false,
		canSeePlan = false,
		canImpersonate = false,
		workspace = 'DMUN',
		reload
	}: {
		people: Person[];
		groups?: Group[];
		eventId: number | null;
		canEdit: boolean;
		// Gruppen im Panel ändern (groups.edit)
		canEditGroups?: boolean;
		// Slack-Konto zeigen und ändern (slack.send_test)
		canSlack?: boolean;
		// „Mein Plan“ der Person ansehen (people.plan)
		canSeePlan?: boolean;
		// Als die Person anmelden (nur Global Admins)
		canImpersonate?: boolean;
		workspace?: Workspace;
		reload: () => void;
	} = $props();

	async function impersonate(person: Person) {
		const ok = await confirmDialog({
			title: `Als ${person.name} anmelden?`,
			text: 'Du siehst und darfst dann nur noch, was diese Person darf. Änderungen stehen im Verlauf mit deinem Namen dabei.',
			confirmLabel: 'Anmelden'
		});
		if (!ok) return;
		const res = await fetch('/api/impersonation', {
			method: 'POST',
			headers: { 'content-type': 'application/json' },
			body: JSON.stringify({ personId: person.id })
		}).catch(() => null);
		if (res?.ok) return location.assign('/');
		const body = await res?.json().catch(() => null);
		toast.error(body?.message ?? 'Das hat nicht geklappt.');
	}

	let query = $state('');
	// Liste oder Anwesenheitsübersicht (steht in der URL)
	const overview = $derived(param('ansicht') === 'anwesenheit');
	// Aufgaben (Spülen …) je Person; ohne „Ablaufplan ansehen“ fehlt der Tab wie die Spalte
	const choreView = $derived(param('ansicht') === 'aufgaben');
	let chores = $state<Chore[] | null>(null);
	$effect(() => {
		const id = eventId;
		if (choreView && id)
			ask<Chore[]>('chores', { eventId: id })
				.catch(() => [])
				.then((c) => id === eventId && (chores = c));
	});
	let days = $state<ScheduleDay[]>([]);
	$effect(() => {
		if (overview && eventId) fetchDays(eventId).then((d) => (days = d));
	});
	let filter = $state<'all' | 'no_email'>('all');
	const withoutEmail = $derived(people.filter((p) => !p.email).length);
	// Ist die letzte Lücke gefüllt, verschwindet der Filter und mit ihm seine Wirkung.
	const onlyMissing = $derived(filter === 'no_email' && withoutEmail > 0);
	const shown = $derived.by(() => {
		const q = query.trim().toLowerCase();
		return people.filter(
			(p) =>
				(!onlyMissing || !p.email) &&
				(!q ||
					p.name.toLowerCase().includes(q) ||
					p.email?.includes(q) ||
					p.alias?.toLowerCase().includes(q))
		);
	});
	// Einteilungen je Person; ohne „Ablaufplan ansehen“ lehnt der Server ab, dann fehlt die Spalte
	let counts = $state<Record<number, number> | null>(null);
	$effect(() => {
		people;
		const id = eventId;
		if (id)
			ask<Record<number, number>>('assignmentCounts', { eventId: id })
				.catch(() => null)
				.then((c) => id === eventId && (counts = c));
	});
	const groupsOf = (id: number) =>
		groups
			.filter((g) => g.personIds.includes(id))
			.map((g) => g.name)
			.join(', ');

	// Liste: Klick auf den Spaltenkopf sortiert
	let sort = $state<Sort>({ by: 'name', desc: false });
	const COLUMNS: Record<string, (p: Person) => string | number | null> = {
		name: (p) => p.name,
		email: (p) => p.email,
		groups: (p) => groupsOf(p.id),
		// nach dem ersten Tag; wer immer da ist, steht unten
		presence: (p) => p.presences.map((x) => x.from).sort()[0] ?? null,
		driving: (p) => (p.noDriving ? 1 : null),
		slack: (p) => (p.slackId && p.slackWorkspace === workspace ? 1 : null),
		counts: (p) => counts?.[p.id] ?? 0
	};
	const sorted = $derived(sortRows(shown, COLUMNS[sort.by], sort.desc));

	// ---- Seitenpanel: person null = neu ----------------------------------------
	let form = $state<{
		person: Person | null;
		name: string;
		email: string;
		noDriving: boolean;
		presences: PresenceRow[];
		// Nur angeklickte Gruppen: die Liste kann beim Öffnen über einen Link noch fehlen oder veralten.
		groups: Record<number, boolean>;
	} | null>(null);
	const isMember = (g: Group) => form?.person != null && g.personIds.includes(form.person.id);
	const groupChanges = () =>
		groups.filter((g) => form && g.id in form.groups && form.groups[g.id] !== isMember(g));
	let saving = $state(false);
	// Nur ein Vorschlag auf Knopfdruck - die Adresse entscheidet, wer den Plan sieht.
	const suggestion = $derived.by(() => {
		const local = form ? expectedLocalPart(form.name) : '';
		return local && !form?.email.trim() ? `${local}@dmun.de` : '';
	});
	const presencesChanged = () =>
		form != null &&
		JSON.stringify(form.presences) !== JSON.stringify((form.person?.presences ?? []).map(toRow));
	const dirty = $derived(
		form != null &&
			!saving &&
			(form.name !== (form.person?.name ?? '') ||
				form.email !== (form.person?.email ?? '') ||
				form.noDriving !== (form.person?.noDriving ?? false) ||
				presencesChanged() ||
				groupChanges().length > 0)
	);

	// Einfache Formatprüfung gegen Tippfehler; ein leeres Feld ist gültig.
	const EMAIL_RE = /^[^\s@]+@[^\s@]+\.[^\s@]+$/;
	const emailValid = $derived(!form?.email.trim() || EMAIL_RE.test(form.email.trim()));

	async function open(person: Person | null) {
		if (!(await leavePanel())) return;
		mergeIntoId = null;
		form = {
			person,
			name: person?.name ?? '',
			email: person?.email ?? '',
			noDriving: person?.noDriving ?? false,
			presences: (person?.presences ?? []).map(toRow),
			groups: {}
		};
		if (person && canSlack) loadSlackUsers();
		navigate({ offen: person?.id ?? null });
	}

	function close() {
		form = null;
		navigate({ offen: null });
	}
	useOpen(
		() => (canEdit ? people : []),
		() => form?.person?.id,
		open
	);

	async function save() {
		if (
			!form?.name.trim() ||
			!eventId ||
			!emailValid ||
			form.presences.some((r) => rowError(r)) ||
			saving
		)
			return;
		const mine = form;
		const { person, name, email } = form;
		const presences = presencesChanged() ? form.presences.map(fromRow) : null;
		const members = groupChanges().map((g) => ({ groupId: g.id, member: form!.groups[g.id] }));
		const id = eventId;
		const input = { name: name.trim(), email: email.trim() || null, noDriving: form.noDriving };
		// Nur Geändertes: was andere inzwischen gespeichert haben, bleibt.
		const changed = {
			...(input.name !== person?.name && { name: input.name }),
			...(input.email !== (person?.email ?? null) && { email: input.email }),
			...(input.noDriving !== person?.noDriving && { noDriving: input.noDriving })
		};
		saving = true;
		const ok = await act(async () => {
			let personId = person?.id;
			if (person) {
				if (Object.keys(changed).length)
					await client.mutate.updatePerson({ __args: { id: person.id, ...changed } });
			} else
				personId = (await client.mutate.createPerson({
					__args: { eventId: id, ...input },
					id: true
				}))!.id;
			if (presences) await setPresences([personId!], presences);
			for (const m of members)
				await client.mutate.setGroupMember({ __args: { ...m, personId: personId! } });
		});
		if (ok && form === mine) close();
		saving = false;
		if (ok) reload();
	}

	// ---- Slack-Konto ------------------------------------------------------------
	let slackUsers = $state<{ id: string; label: string }[] | null>(null);
	let slackUsersOf = '';
	async function loadSlackUsers() {
		if (slackUsersOf === workspace) return;
		slackUsersOf = workspace;
		try {
			slackUsers = (
				await client.query.slackUsers({ __args: { workspace }, id: true, label: true })
			).toSorted((a, b) => a.label.localeCompare(b.label, 'de'));
		} catch {
			slackUsers = [];
		}
	}
	async function setSlack(person: Person, slackId: string | null) {
		const ok = await act(() =>
			change('setPersonSlack', { eventId: eventId!, personId: person.id, workspace, slackId })
		);
		if (!ok) return;
		toast.success(
			slackId
				? `Slack-Konto für ${person.name} gespeichert.`
				: `Slack-Konto von ${person.name} entfernt.`
		);
		person.slackId = slackId;
		person.slackWorkspace = slackId ? workspace : null;
		reload();
	}

	const setPresences = (personIds: number[], presences: ReturnType<typeof fromRow>[]) =>
		change('setPresences', { personIds, eventId: eventId!, presences });

	// ---- Anwesenheit für mehrere auf einmal ------------------------------------
	let slackImport = $state(false);
	async function openSlackImport() {
		if (await leavePanel()) slackImport = true;
	}
	let bulk = $state<{ ids: Set<number>; rows: PresenceRow[] } | null>(null);
	async function openBulk() {
		if (await leavePanel()) bulk = { ids: new Set(), rows: [] };
	}
	function setBulk(ids: number[], on: boolean) {
		const next = new Set(bulk!.ids);
		for (const id of ids) on ? next.add(id) : next.delete(id);
		bulk!.ids = next;
	}
	// Schon Eingetragenes würde ersetzt
	const overwritten = $derived(
		bulk ? people.filter((p) => bulk!.ids.has(p.id) && p.presences.length).length : 0
	);
	async function saveBulk() {
		if (!bulk) return;
		const { ids, rows } = bulk;
		saving = true;
		const ok = await act(() => setPresences([...ids], rows.map(fromRow)));
		if (ok) bulk = null;
		saving = false;
		if (ok) reload();
	}

	async function remove(person: Person) {
		if (
			!(await confirmDialog({
				title: `„${person.name}“ löschen?`,
				text: 'Einteilungen, Gruppen, Startorte und Getränkestriche der Person verschwinden mit, die Striche fehlen dann in der Abrechnung. 30 Tage lang lässt sie sich samt allem aus dem Papierkorb zurückholen.',
				confirmLabel: 'Löschen',
				danger: true
			}))
		)
			return;
		if (!(await act(() => client.mutate.deletePerson({ __args: { id: person.id } })))) return;
		close();
		reload();
	}

	// ---- Zusammenführen (doppelt angelegte Person, z. B. Tippfehler im Import) ----
	let mergeIntoId = $state<number | null>(null);
	// Ähnlichste Namen zuerst - die doppelte Person steht so meist ganz oben.
	const mergeCandidates = $derived.by(() => {
		const source = form?.person;
		if (!source) return [];
		return people
			.filter((p) => p.id !== source.id)
			.map((p) => ({ ...p, score: nameSimilarity(source.name, p.name) }))
			.sort((a, b) => b.score - a.score);
	});

	async function merge(source: Person) {
		const target = people.find((p) => p.id === mergeIntoId);
		if (!target) return;
		if (
			!(await confirmDialog({
				title: `„${source.name}“ in „${target.name}“ zusammenführen?`,
				text: `Einteilungen, Gruppen, Startorte und Getränkestriche gehen auf „${target.name}“ über, E-Mail, Slack-Konto und Anwesenheit nur, wo sie dort fehlen. „${source.name}“ wird gelöscht und lässt sich 30 Tage lang aus dem Papierkorb zurückholen. Was übergegangen ist, bleibt dann trotzdem bei „${target.name}“.`,
				confirmLabel: 'Zusammenführen',
				danger: true
			}))
		)
			return;
		if (
			!(await act(() =>
				client.mutate.mergePerson({ __args: { id: source.id, intoId: target.id } })
			))
		)
			return;
		close();
		reload();
	}
</script>

<PageHead
	help="personen"
	title="Personen"
	text="Das Team dieses Jahrgangs. Nur mit hinterlegter E-Mail sieht jemand nach dem Login den eigenen Plan."
>
	{#if eventId}<MoreMenu kind={canEdit ? 'person' : undefined} {eventId} onRestored={reload}>
			{#if canEdit && canSlack}<li>
					<button onclick={openSlackImport}>
						<i class="ph-fill ph-slack-logo" aria-hidden="true"></i> Aus Slack
					</button>
				</li>{/if}
			{#if canEdit}<li>
					<button onclick={openBulk} disabled={!people.length}>
						<i class="ph-duotone ph-clock" aria-hidden="true"></i> Anwesenheit festlegen
					</button>
				</li>{/if}
			<li>
				<a href="/druck?event={eventId}&art=person" target="_blank" rel="noopener">
					<i class="ph-duotone ph-printer" aria-hidden="true"></i> Pläne drucken
				</a>
			</li>
		</MoreMenu>{/if}
	{#if canEdit}
		<button class="btn btn-primary btn-sm" onclick={() => open(null)} disabled={!eventId}>
			<i class="ph-bold ph-plus" aria-hidden="true"></i> Person
		</button>
	{/if}
</PageHead>

{#if !eventId}
	<p class="text-base-content/70 text-sm">Wähle zuerst links eine Veranstaltung.</p>
{:else if !people.length}
	<MascotNote who="ping" quip="Ich habe laut gegurrt. Niemand hat geantwortet.">
		Noch keine Personen. {canEdit
			? canSlack
				? 'Hol sie oben mit „Aus Slack“ aus einem Channel, lege sie einzeln an oder importiere einen Masterplan unter „Veranstaltungen & Daten“.'
				: 'Lege sie einzeln an oder importiere einen Masterplan unter „Veranstaltungen & Daten“.'
			: ''}
	</MascotNote>
{:else}
	<div class="flex flex-col gap-4">
		<div class="flex flex-wrap items-center gap-3">
			<Segmented
				label="Ansicht"
				value={overview ? 'presence' : choreView ? 'chores' : 'list'}
				onchange={(v) =>
					navigate({
						ansicht: v === 'presence' ? 'anwesenheit' : v === 'chores' ? 'aufgaben' : null
					})}
				options={[
					{ id: 'list', label: 'Liste', icon: 'ph-list-bullets' },
					{ id: 'presence', label: 'Anwesenheit', icon: 'ph-calendar-check' },
					...(counts ? [{ id: 'chores' as const, label: 'Aufgaben', icon: 'ph-broom' }] : [])
				]}
			/>
			<label class="input input-sm w-72 max-w-full">
				<i class="ph-bold ph-magnifying-glass opacity-50" aria-hidden="true"></i>
				<input
					type="search"
					placeholder="Name, E-Mail oder KI-Name"
					aria-label="Personen suchen"
					bind:value={query}
				/>
			</label>
			{#if withoutEmail}
				<Segmented
					label="Filter"
					bind:value={filter}
					options={[
						{ id: 'all', label: `Alle ${people.length}` },
						{ id: 'no_email', label: `Ohne E-Mail ${withoutEmail}` }
					]}
				/>
			{:else}
				<span class="text-base-content/70 text-sm">{people.length} Personen, alle mit E-Mail</span>
			{/if}
		</div>

		{#if overview}
			<PresenceOverview people={shown} {days} onOpen={canEdit ? open : undefined} />
		{:else if choreView}
			{#if chores && eventId}<ChoreOverview people={shown} {chores} {eventId} />{/if}
		{:else}
			{@const cell = 'text-base-content/75 truncate py-1 pr-4'}
			<div class="@container" data-tour="liste">
				<table class="w-full table-fixed text-left text-sm">
					<thead>
						<tr class="text-base-content/70 border-base-300 border-b">
							<SortTh label="Name" by="name" bind:sort class="py-1 pr-4 pl-3" />
							<SortTh label="E-Mail" by="email" bind:sort class="hidden py-1 pr-4 @lg:table-cell" />
							<SortTh label="Gruppen" by="groups" bind:sort class="py-1 pr-4" />
							<SortTh
								label="Anwesenheit"
								by="presence"
								bind:sort
								class="hidden py-1 pr-4 @4xl:table-cell"
							/>
							<SortTh
								label="Fahren"
								by="driving"
								bind:sort
								class="hidden w-28 py-1 pr-4 @3xl:table-cell"
							/>
							<SortTh
								label="Slack-Konto"
								by="slack"
								bind:sort
								class="hidden w-32 py-1 pr-4 @5xl:table-cell"
							/>
							{#if counts}<SortTh
									label="Einteilungen"
									by="counts"
									bind:sort
									class="hidden w-32 py-1 pr-3 text-right @2xl:table-cell"
								/>{/if}
						</tr>
					</thead>
					<tbody>
						{#each sorted as p (p.id)}
							{@const on = form?.person?.id === p.id}
							<tr
								class="border-base-300/70 relative h-8 border-b pointer-coarse:h-11 {on
									? 'bg-base-200'
									: ''} {canEdit ? 'hover:bg-base-200' : ''}"
							>
								<td class="truncate py-1 pr-4 pl-3 font-medium">
									{#if on}<span
											aria-hidden="true"
											class="bg-accent absolute inset-y-1 left-0.5 w-1.5 rounded-full"
										></span>{/if}
									{#if canEdit}
										<!-- Die Fläche des Knopfs ist die ganze Zeile -->
										<button
											type="button"
											class="cursor-pointer after:absolute after:inset-0"
											onclick={() => open(p)}
										>
											{p.name}
										</button>
									{:else}{p.name}{/if}
									{#if !p.email}<span class="text-caution block text-xs font-normal @lg:hidden">
											E-Mail fehlt
										</span>{/if}
								</td>
								<td class="hidden @lg:table-cell {cell}">
									{#if p.email}{p.email}{:else}<span class="text-caution">E-Mail fehlt</span>{/if}
								</td>
								<td class={cell}>{groupsOf(p.id)}</td>
								<td class="hidden @4xl:table-cell {cell}">
									{p.presences.length ? presencesLabel(p.presences) : 'immer'}
								</td>
								<td class="hidden @3xl:table-cell {cell}">{p.noDriving ? 'fährt nicht' : ''}</td>
								<td class="hidden @5xl:table-cell {cell}">
									{#if p.slackId && p.slackWorkspace === workspace}<i
											class="ph-bold ph-check mr-1"
											aria-hidden="true"
										></i>gespeichert{/if}
								</td>
								{#if counts}<td
										class="hidden py-1 pr-3 text-right tabular-nums @2xl:table-cell {counts[p.id]
											? ''
											: 'text-base-content/60'}"
									>
										{counts[p.id] ?? 0}
									</td>{/if}
							</tr>
						{:else}
							<tr class="border-base-300/70 border-b">
								<td colspan="7" class="text-base-content/70 py-6">Niemand gefunden.</td>
							</tr>
						{/each}
					</tbody>
				</table>
			</div>
		{/if}
	</div>
{/if}

{#if form}
	{#key form.person?.id}
		<SidePanel title={form.person?.name ?? 'Neue Person'} {dirty} onClose={close}>
			<label class="flex flex-col gap-1">
				<span class="text-sm font-bold">Name</span>
				<input
					class="input w-full"
					bind:value={form.name}
					data-autofocus
					onkeydown={(e) => e.key === 'Enter' && save()}
				/>
				{#if form.person?.alias}
					<span class="text-base-content/70 text-sm">
						Für KI-Assistenten: <span class="font-medium">{form.person.alias}</span>
					</span>
				{/if}
			</label>
			<div class="flex flex-col gap-1">
				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">E-Mail fürs Login</span>
					<input
						class="input w-full {emailValid ? '' : 'input-error'}"
						type="email"
						bind:value={form.email}
						aria-invalid={!emailValid}
						onkeydown={(e) => e.key === 'Enter' && save()}
					/>
				</label>
				{#if !emailValid}
					<p class="text-danger text-sm">Das ist keine gültige E-Mail-Adresse.</p>
				{:else if suggestion}
					<p class="text-sm">
						<button
							type="button"
							class="btn btn-outline btn-xs"
							onclick={() => form && (form.email = suggestion)}
						>
							{suggestion} übernehmen
						</button>
					</p>
				{/if}
				<p class="text-base-content/70 text-sm">
					Wer sich mit genau dieser Adresse anmeldet, sieht den Plan dieser Person. Darüber findet
					TMK-Bot auch das Slack-Konto, wenn unten keins gespeichert ist.
				</p>
			</div>

			<label class="flex cursor-pointer items-start gap-2 text-sm">
				<input
					type="checkbox"
					class="checkbox checkbox-sm checkbox-primary mt-0.5"
					bind:checked={form.noDriving}
				/>
				<span class="flex flex-col">
					<span>Kann/Will nicht fahren</span><span class="text-base-content/70">
						Fährt die Person trotzdem, gibt es eine Warnung.
					</span>
				</span>
			</label>

			<div class="flex flex-col gap-2">
				<h3 class="text-sm font-bold">
					Anwesenheit <span class="text-base-content/70 font-normal">in dieser Veranstaltung</span>
				</h3>
				<PresenceEditor bind:rows={form.presences} />
			</div>

			{#if form.person}
				{@const person = form.person}
				{#if canSlack}
					{@const saved = person.slackWorkspace === workspace ? person.slackId : null}
					{@const label = saved ? slackUsers?.find((u) => u.id === saved)?.label : null}
					<div class="flex flex-col gap-1 text-sm">
						<h3 class="font-bold">Slack <span class="font-normal">({workspace})</span></h3>
						{#if saved}
							<p class="flex flex-wrap items-baseline gap-x-3">
								<span>
									<i class="ph-fill ph-slack-logo" aria-hidden="true"></i>
									{label ?? (slackUsers ? 'Konto nicht mehr im Workspace' : 'Lädt …')}
								</span>
								<button
									type="button"
									class="link link-hover"
									onclick={() => setSlack(person, null)}
								>
									Entfernen
								</button>
							</p>
						{:else}
							<p class="text-base-content/70">
								Kein Konto gespeichert. Beim Versand wird es über E-Mail oder Namen gesucht.
							</p>
						{/if}
						{#if slackUsers?.length}
							<PersonSelect
								id="person-slack"
								label="Slack-Konto wählen"
								placeholder={saved ? 'Anderes Konto wählen' : 'Konto wählen'}
								people={slackUsers.map((u) => ({ id: u.id, name: u.label }))}
								onpick={(id) => setSlack(person, id)}
							/>
						{/if}
					</div>
				{/if}
				{#if canEditGroups && groups.length}
					<fieldset class="flex flex-col gap-1 text-sm">
						<legend class="mb-1 font-bold">Gruppen</legend>
						<div class="grid grid-cols-2 gap-x-4 gap-y-1">
							{#each groups as g (g.id)}
								<label class="flex items-center gap-2">
									<input
										type="checkbox"
										class="checkbox checkbox-sm checkbox-primary"
										checked={form.groups[g.id] ?? isMember(g)}
										onchange={(e) => form && (form.groups[g.id] = e.currentTarget.checked)}
									/>
									{g.name}
								</label>
							{/each}
						</div>
					</fieldset>
				{:else if groupsOf(person.id)}
					<p class="text-sm"><strong>Gruppen:</strong> {groupsOf(person.id)}</p>
				{/if}
				{#if mergeCandidates.length}
					<details class="border-base-300 border-t pt-4">
						<summary
							class="text-base-content/75 hover:text-base-content w-fit cursor-pointer text-sm"
						>
							Doppelt angelegt? Zusammenführen
						</summary>
						<div class="mt-3 flex flex-col gap-2">
							<label class="flex flex-col gap-1 text-sm">
								<span>Einteilungen und Gruppen übertragen auf</span>
								<select class="select select-sm w-full" bind:value={mergeIntoId}>
									<option value={null}>Person wählen</option>
									{#each mergeCandidates as c (c.id)}<option value={c.id}>
											{c.name}{c.email ? ` (${c.email})` : ''}
										</option>{/each}
								</select>
							</label>
							<button
								class="btn btn-outline btn-sm self-start"
								onclick={() => merge(person)}
								disabled={mergeIntoId == null}
							>
								Zusammenführen
							</button>
						</div>
					</details>
				{/if}
			{/if}
			{#if canSeePlan && form?.person && eventId}<a
					class="btn btn-ghost btn-sm self-start"
					href="/plan?event={eventId}&person={form.person.id}"
				>
					<i class="ph-duotone ph-eye" aria-hidden="true"></i> „Mein Plan“ ansehen
				</a>{/if}
			{#if canImpersonate && form?.person?.email}
				{@const person = form.person}
				<button
					type="button"
					class="btn btn-ghost btn-sm self-start"
					onclick={() => impersonate(person)}
				>
					<i class="ph-duotone ph-mask-happy" aria-hidden="true"></i> Als diese Person anmelden
				</button>
			{/if}
			{#if form?.person && eventId}<a
					class="btn btn-ghost btn-sm self-start"
					href="/druck?event={eventId}&art=person&id={form.person.id}"
					target="_blank"
					rel="noopener"
				>
					<i class="ph-duotone ph-printer" aria-hidden="true"></i> Plan drucken
				</a>{/if}
			{#if form?.person}<History kind="person" id={form.person.id} />{/if}

			{#snippet footer()}
				{#if form?.person}<button
						class="btn btn-ghost btn-sm text-danger"
						onclick={() => remove(form!.person!)}
					>
						Löschen
					</button>{/if}
				<button
					class="btn btn-primary ml-auto"
					onclick={save}
					disabled={saving ||
						!form?.name.trim() ||
						!emailValid ||
						form.presences.some((r) => rowError(r))}
				>
					{form?.person ? 'Speichern' : 'Anlegen'}
				</button>
			{/snippet}
		</SidePanel>
	{/key}
{/if}

{#if slackImport && eventId}
	<SlackImport
		{eventId}
		{workspace}
		{groups}
		{canEditGroups}
		onClose={() => (slackImport = false)}
		onImported={reload}
	/>
{/if}

{#if bulk}
	<SidePanel
		title="Anwesenheit festlegen"
		subtitle="Nur für diese Veranstaltung"
		dirty={!saving && (bulk.ids.size > 0 || bulk.rows.length > 0)}
		onClose={() => (bulk = null)}
	>
		<PresenceEditor bind:rows={bulk.rows} />
		{#if overwritten}
			<p role="status" class="bg-warning/15 px-3 py-2 text-sm">
				Bei {overwritten}
				{overwritten === 1 ? 'Person' : 'Personen'} wird die bisherige Anwesenheit ersetzt.
			</p>
		{/if}
		<PeoplePicker
			{people}
			{groups}
			selected={bulk.ids}
			onToggle={(id) => setBulk([id], !bulk!.ids.has(id))}
			onSet={setBulk}
		/>
		{#snippet footer()}
			<button class="btn btn-ghost" onclick={leavePanel}>Abbrechen</button>
			<button
				class="btn btn-primary ml-auto"
				onclick={saveBulk}
				disabled={saving || !bulk?.ids.size || bulk.rows.some((r) => rowError(r))}
			>
				{bulk?.ids.size
					? `Für ${bulk.ids.size} ${bulk.ids.size === 1 ? 'Person' : 'Personen'} speichern`
					: 'Speichern'}
			</button>
		{/snippet}
	</SidePanel>
{/if}
