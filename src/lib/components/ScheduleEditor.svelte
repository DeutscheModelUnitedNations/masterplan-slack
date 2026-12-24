<!--
	Der Ablaufplan: Tag wählen, Punkte als Liste oder Kalender, Bearbeiten im Seitenpanel daneben.
	Ohne schedule.edit öffnet ein Klick nur die Details.
-->
<script lang="ts">
	import { splitBase, type VehicleTrip } from '#lib/shuttles.ts';
	import { ask, change } from '#lib/api/raw.ts';
	import { offerSync } from '#lib/api/splitSync.ts';
	import { splitSiblings } from '#lib/itemPanel.ts';
	import { stateOf, type ItemConflict, type ItemState } from '#lib/itemState.ts';
	import { toast } from 'svelte-sonner';
	import { onMount, tick, untrack } from 'svelte';
	import { prefersReducedMotion } from 'svelte/motion';
	import { slide } from 'svelte/transition';
	import { fetchVehicles } from '#lib/api/places.ts';
	import {
		vehicleLabel,
		type Group,
		type Location,
		type Person,
		type ScheduleDay,
		type ScheduleItem,
		type Vehicle
	} from '#lib/types.ts';
	import MascotNote from './MascotNote.svelte';
	import ItemPanel from './ItemPanel.svelte';
	import ItemDetails from './ItemDetails.svelte';
	import Menu from './Menu.svelte';
	import PersonFilter from './PersonFilter.svelte';
	import MoreMenu from './MoreMenu.svelte';
	import PageHead from './PageHead.svelte';
	import CalendarView from './CalendarView.svelte';
	import ScheduleList from './ScheduleList.svelte';
	import Segmented from './Segmented.svelte';
	import SidePanel from './SidePanel.svelte';
	import DayTabs from './DayTabs.svelte';
	import WarningFixes from './WarningFixes.svelte';
	import WarningList from './WarningList.svelte';
	import {
		PLANNING_KINDS,
		warningSections,
		type Warning,
		type WarningRow
	} from '#lib/positions.ts';
	import { compareFor, fixesFor, itemsOf, type Fix } from '#lib/warningFixes.ts';
	import type { Chore } from '#lib/chores.ts';
	import { indexLocations } from '#lib/locations.ts';
	import { parseMinutes, todayISO, toISODate } from '#lib/utils/dates.ts';
	import { choiceDialog, confirmDialog } from '#lib/utils/dialogs.svelte.ts';
	import { leavePanel } from '#lib/utils/panel.ts';
	import { filterOptions, matchesItem, selectionOf } from '#lib/filter.ts';
	import {
		filterKeys,
		navigate,
		param,
		setFilter,
		useDay,
		useOpen
	} from '#lib/utils/url.svelte.ts';
	import { client } from '#lib/api/rumbleClient/client.ts';
	import { act } from '#lib/api/call.ts';
	import { fetchDays, fetchItems, isoDate } from '#lib/api/schedule.ts';

	let {
		people,
		locations,
		groups,
		eventId,
		refreshKey = 0,
		live = false,
		canEdit,
		canSeeWarnings = false,
		canAddVehicle = false,
		canSend = false
	}: {
		people: Person[];
		locations: Location[];
		groups: Group[];
		eventId: number | null;
		// Hochzaehlen, um Tage/Punkte neu zu laden (z. B. nach einem Import).
		refreshKey?: number;
		// Live-Verbindung steht
		live?: boolean;
		canEdit: boolean;
		// shuttles.read: Planungswarnungen aus dem Lagebild (Shuttles passen nicht zum Plan)
		canSeeWarnings?: boolean;
		// shuttles.edit: im Programmpunkt ein neues Fahrzeug anlegen
		canAddVehicle?: boolean;
		// slack.send_live: Hinweis auf Personen, deren gesendeter Plan veraltet ist
		canSend?: boolean;
	} = $props();

	// Die Seite baut den Editor je Veranstaltung neu auf, `eventId` ändert sich hier also nicht.
	let days = $state<ScheduleDay[]>([]);
	const chosen = useDay(() => days);
	const selectedDayId = $derived(chosen.id);
	let items = $state<ScheduleItem[]>([]);
	let loadingItems = $state(false);
	let vehicles = $state<Vehicle[]>([]);

	async function loadDays() {
		days = eventId ? await fetchDays(eventId) : [];
	}

	// Beim Nachladen desselben Tages bleibt der Plan stehen; es zählt nur die zuletzt gestartete Abfrage.
	let loadedDayId: number | null = null;
	let request = 0;
	async function loadItems() {
		const dayId = selectedDayId;
		const mine = ++request;
		if (!dayId) {
			items = [];
			loadedDayId = null;
			return;
		}
		loadingItems = dayId !== loadedDayId;
		const [rows, cars] = await Promise.all([
			fetchItems(dayId, locations),
			fetchVehicles(eventId!).catch(() => vehicles)
		]);
		if (mine !== request) return;
		items = rows;
		vehicles = cars;
		loadedDayId = dayId;
		loadingItems = false;
		loadWarnings();
		loadOutdated();
	}

	// ---- Im Kalender gezogen: nur die Zeiten ändern sich, mit demselben Überschreibschutz wie im Panel ----
	async function saveState(id: number, base: ItemState, next: ItemState): Promise<boolean> {
		const { dayId, ...input } = next;
		let conflict: ItemConflict | null = null;
		const ok = await act(async () => {
			conflict = await change<ItemConflict | null>('updateItem', { id, dayId, base, ...input });
		});
		if (ok && conflict)
			toast.error(
				`Nicht gespeichert: ${(conflict as ItemConflict).by ?? 'Jemand anderes'} hat „${base.title}“ inzwischen geändert. Hier steht jetzt der neue Stand.`
			);
		return ok && !conflict;
	}
	async function moveItem(item: ScheduleItem, time: string, endTime: string | null) {
		if (!(await leavePanel())) return;
		const was = stateOf(item);
		const now = { ...was, time, endTime };
		const { siblings } = splitSiblings(items, item);
		if (await saveState(item.id, was, now)) {
			const synced = await offerSync(item.id, siblings.length, was, now);
			toast.success(
				`„${item.title}“ ist jetzt ${endTime ? `${time}–${endTime}` : `um ${time}`}${synced ? ', die anderen Teilfahrten sind mitverschoben' : ''}.`,
				{
					duration: 10_000,
					action: {
						label: 'Rückgängig',
						onClick: async () => {
							if (!(await leavePanel())) return;
							if (await saveState(item.id, now, was)) {
								if (synced) {
									const shift = parseMinutes(was.time)! - parseMinutes(now.time)!;
									await act(() =>
										client.mutate.syncSplit({
											__args: { itemId: item.id, fields: ['time'], shift }
										})
									);
								}
								toast.success(
									`„${item.title}“ ist wieder ${was.endTime ? `${was.time}–${was.endTime}` : `um ${was.time}`}.`
								);
							}
							await loadItems();
						}
					}
				}
			);
		}
		await loadItems();
	}

	// Dieselbe Abfrage wie im Slack-Versand; gesendet wird weiterhin nur dort und von Hand.
	let outdated = $state<{ dayId: number; count: number }[]>([]);
	async function loadOutdated() {
		if (canSend && eventId)
			outdated = await ask<typeof outdated>('outdatedPlans', { eventId }).catch(() => []);
	}
	const outdatedHere = $derived(outdated.find((o) => o.dayId === selectedDayId)?.count ?? 0);

	let allWarnings = $state<(Warning & { muted: boolean })[]>([]);
	const warnings = $derived(allWarnings.filter((w) => !w.muted));
	const muted = $derived(allWarnings.filter((w) => w.muted));
	const sections = $derived(warningSections(warnings));
	const warningTitle = $derived.by(() => {
		const count = (urgent: boolean) =>
			sections.filter((s) => s.urgent === urgent).reduce((n, s) => n + s.rows.length, 0);
		const [urgent, check] = [count(true), count(false)];
		return [
			urgent && (urgent === 1 ? 'Eine wichtige Warnung' : `${urgent} wichtige Warnungen`),
			check &&
				(urgent ? `${check} zum Prüfen` : check === 1 ? 'Eine Warnung' : `${check} Warnungen`)
		]
			.filter(Boolean)
			.join(', ');
	});
	// „Leerfahrt anlegen“: neuer Punkt, vom Server vorausgefüllt; gespeichert wird erst im Dialog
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
		panel = {
			key: ++panelKey,
			item: null,
			dayId: (draft as Partial<ScheduleItem>).dayId!,
			time: null,
			draft
		};
		navigate({ offen: null });
	}
	// Tagesbeginn je Person und Shuttles des Tages (aus dem Lagebild) für den Hinweis an jeder Person.
	let plan = $state<{ starts: Map<number, number | null>; shuttles: ScheduleItem[] } | null>(null);
	// Für die Vorschläge unter „Lösen“
	let trips = $state<VehicleTrip[]>([]);
	let chores = $state<Chore[]>([]);
	let warningsOf: number | null = null;
	async function loadWarnings() {
		const dayId = selectedDayId;
		// Bis die neuen da sind, keine vom vorigen Tag
		if (dayId !== warningsOf) {
			allWarnings = [];
			plan = null;
			warningsOf = dayId;
		}
		if (!canSeeWarnings || !dayId) {
			plan = null;
			return (allWarnings = []);
		}
		const now = new Date();
		const forFixes = canEdit
			? Promise.all([
					ask<VehicleTrip[]>('vehicleTrips', { eventId }).catch(() => []),
					ask<Chore[]>('chores', { eventId }).catch(() => [])
				])
			: null;
		const lage = await ask<{
			warnings: (Warning & { muted: boolean })[];
			starts: { personId: number; locationId: number | null }[];
			shuttles: ScheduleItem[];
		}>('lagebild', {
			dayId,
			today: toISODate(now),
			minutes: now.getHours() * 60 + now.getMinutes()
		});
		const extra = await forFixes;
		if (dayId !== selectedDayId) return;
		if (extra) [trips, chores] = extra;
		allWarnings = lage.warnings.filter((w) => PLANNING_KINDS.includes(w.kind));
		plan = {
			starts: new Map(lage.starts.map((s) => [s.personId, s.locationId])),
			shuttles: lage.shuttles
		};
	}

	const locationIndex = $derived(indexLocations(locations));
	const itemLink = (item: ScheduleItem) => ({
		href: `/ablauf?event=${eventId}&tag=${selectedDayId}&offen=${item.id}`,
		onclick: (e: MouseEvent) => {
			// Mit Strg/Umschalt oder der mittleren Taste öffnet der Browser den Link selbst
			if (e.ctrlKey || e.metaKey || e.shiftKey) return;
			e.preventDefault();
			openItem(item);
		}
	});
	// Warnung, deren Vorschläge gerade aufgeklappt sind (ihr erster Schlüssel)
	let solving = $state<string | null>(null);
	const fixes = (w: WarningRow) => {
		const date = days.find((d) => d.id === selectedDayId)?.date ?? null;
		return fixesFor(w, {
			items,
			date,
			people,
			vehicles,
			// Tage in Planung zählen nur für sich selbst
			trips: trips.filter((t) => !t.planning || isoDate(t.date) === date),
			chores,
			plan,
			index: locationIndex
		});
	};
	async function applyFix(fix: Fix) {
		if (fix.open === 'transfer') return addTransfer(fix.itemId);
		const item = items.find((i) => i.id === fix.itemId);
		if (!item || !(await leavePanel())) return;
		if (fix.open === 'split') {
			panel = { key: ++panelKey, item, dayId: item.dayId, time: null, splitNow: true };
			navigate({ offen: item.id });
			return;
		}
		const was = stateOf(item);
		const next = fix.next!;
		if (await saveState(item.id, was, next))
			toast.success(fix.done!, {
				duration: 10_000,
				action: {
					label: 'Rückgängig',
					onClick: async () => {
						if (!(await leavePanel())) return;
						if (await saveState(item.id, next, was))
							toast.success(`„${item.title}“ ist wieder wie vorher.`);
						await loadItems();
					}
				}
			});
		await loadItems();
	}
	// „Öffnen“: Betroffene und Orte nebeneinander im Kalender, bei den Punkten der Warnung
	async function compare(w: WarningRow) {
		if (!(await leavePanel())) return;
		const { left, right, itemIds } = compareFor(w, items);
		query = '';
		await navigate({
			ansicht: 'kalender',
			filter: left.join('.') || null,
			rechts: right.join('.') || null,
			offen: null
		});
		await tick();
		const boxes = itemIds.flatMap((id) => [
			...document.querySelectorAll<HTMLElement>(`.calendar-item[data-item="${id}"]`)
		]);
		boxes[0]?.scrollIntoView({ block: 'center' });
		boxes[0]?.focus({ preventScroll: true });
		for (const box of boxes)
			box.animate(
				[
					{ outline: '4px solid var(--color-warning)', offset: 0.7 },
					{ outline: '4px solid transparent' }
				],
				2500
			);
	}

	// Wie im Lagebild: gilt für alle, bis sich die beteiligten Daten ändern
	async function mute(keys: string[], on: boolean) {
		await act(async () => {
			for (const key of keys)
				await client.mutate.muteWarning({ __args: { eventId: eventId!, key, muted: on } });
		});
		loadWarnings();
	}

	onMount(loadDays);
	$effect(() => {
		selectedDayId;
		refreshKey;
		loadItems();
	});
	// Import o.ae.: Tage neu laden, Auswahl aber behalten, falls der Tag noch existiert.
	let initialRefresh = true;
	$effect(() => {
		refreshKey;
		if (initialRefresh) {
			initialRefresh = false;
			return;
		}
		untrack(loadDays);
	});

	let selectedDay = $derived(days.find((d) => d.id === selectedDayId) ?? null);

	// Der andere Tag hat andere Punkte, deshalb vorher das offene Panel schließen (fragt bei Änderungen nach).
	async function selectDay(id: number | null) {
		if (id !== selectedDayId && (await leavePanel())) navigate({ tag: id });
	}

	// ---- Ansicht ---------------------------------------------------------------
	// Steht immer ausdrücklich in der URL, sonst sähe man beim Öffnen eines Links die eigene Vorliebe.
	const layout = $derived(param('ansicht') === 'kalender' ? 'calendar' : 'list');
	$effect(() => {
		if (!param('ansicht'))
			navigate(
				{ ansicht: localStorage.getItem('ablauf-ansicht') === 'calendar' ? 'kalender' : 'liste' },
				true
			);
	});
	// Kalender mit zwei Spalten: die haben eigene Filter, der gemeinsame entfällt so lange
	const split = $derived(layout === 'calendar' && param('rechts') != null);
	let query = $state('');
	const picked = $derived(filterKeys());
	const selection = $derived(selectionOf(picked, groups, locations));
	const options = $derived(filterOptions({ people, groups, locations, vehicles }));
	const filtered = $derived(query.trim() !== '' || picked.length > 0);
	const nameOf = $derived(new Map(people.map((p) => [p.id, p.name.toLowerCase()])));
	const shownItems = $derived.by(() => {
		const q = query.trim().toLowerCase();
		const mine = items.filter((i) => matchesItem(selection, i));
		if (!q) return mine;
		return mine.filter(
			(i) =>
				i.title.toLowerCase().includes(q) ||
				i.locationLabel?.toLowerCase().includes(q) ||
				(i.vehicle && vehicleLabel(i.vehicle).toLowerCase().includes(q)) ||
				i.personIds.some((id) => nameOf.get(id)?.includes(q))
		);
	});
	const countOf = $derived.by(() => {
		const map = new Map<number, number>();
		for (const id of items.flatMap((i) => i.personIds)) map.set(id, (map.get(id) ?? 0) + 1);
		return (key: string) => {
			if (key[0] !== 'p') return;
			const n = map.get(Number(key.slice(1))) ?? 0;
			return n === 1 ? '1 Programmpunkt' : `${n || 'keine'} Programmpunkte`;
		};
	});
	const warned = $derived.by(() => {
		const out = new Map<number, string[]>();
		for (const w of warnings) {
			const ids = new Set([
				w.itemId,
				...w.parts.flatMap((p) => (typeof p !== 'string' && 'itemId' in p ? [p.itemId] : []))
			]);
			for (const id of ids) out.set(id, [...new Set([...(out.get(id) ?? []), w.text])]);
		}
		return out;
	});

	// ---- Tag anlegen / bearbeiten -----------------------------------------------
	// id null = neuer Tag
	let dayForm = $state<{ id: number | null; label: string; date: string } | null>(null);
	let dayFormClean = '';
	let savingDay = $state(false);
	const dayDirty = $derived(
		dayForm != null && !savingDay && JSON.stringify(dayForm) !== dayFormClean
	);

	async function openDay(day: ScheduleDay | null) {
		if (!(await leavePanel())) return;
		dayForm = { id: day?.id ?? null, label: day?.label ?? '', date: day?.date ?? '' };
		dayFormClean = JSON.stringify(dayForm);
	}

	async function saveDay() {
		if (!dayForm?.label.trim() || !eventId || savingDay) return;
		const { id, label, date } = dayForm;
		const event = eventId;
		savingDay = true;
		let created: number | null = null;
		const ok = await act(async () => {
			if (id != null)
				await client.mutate.updateDay({ __args: { id, label: label.trim(), date: date || null } });
			else
				created = (
					await client.mutate.createDay({
						__args: { eventId: event, label: label.trim(), date: date || null },
						id: true
					})
				).id;
		});
		if (ok) dayForm = null;
		savingDay = false;
		if (!ok) return;
		await loadDays();
		if (created != null) navigate({ tag: created });
	}

	async function removeDay(day: ScheduleDay) {
		if (!(await leavePanel())) return;
		if (
			!(await confirmDialog({
				title: `„${day.label}“ mit allen Programmpunkten löschen?`,
				text: 'Das lässt sich nicht rückgängig machen, auch nicht über den Papierkorb.',
				mustType: day.label,
				confirmLabel: 'Endgültig löschen',
				danger: true
			}))
		)
			return;
		if (!(await act(() => client.mutate.deleteDay({ __args: { id: day.id } })))) return;
		await loadDays();
	}

	async function togglePlanning(day: ScheduleDay) {
		await act(() =>
			client.mutate.setDayPlanning({ __args: { id: day.id, planning: !day.planning } })
		);
		await loadDays();
	}

	// ---- Programmpunkt im Seitenpanel -------------------------------------------
	// `dayId` ist der Tag beim Öffnen: löscht ihn jemand anderes, springt die Auswahl um, das Panel nicht.
	// `key` baut das Panel für jeden Punkt neu auf, weil es seine Startwerte nur einmal liest.
	let panel = $state.raw<{
		key: number;
		item: ScheduleItem | null;
		dayId: number;
		time: string | null;
		endTime?: string;
		draft?: Partial<ScheduleItem>;
		copy?: boolean;
		splitNow?: boolean;
	} | null>(null);
	let panelKey = 0;
	async function openItem(item: ScheduleItem | null, time: string | null = null, endTime?: string) {
		const dayId = item?.dayId ?? selectedDayId;
		if (dayId == null || !(await leavePanel())) return;
		panel = { key: ++panelKey, item, dayId, time, endTime };
		navigate({ offen: item?.id ?? null });
	}
	// Der gespeicherte Stand als Vorlage; Ungespeichertes fragt leavePanel vorher ab.
	async function duplicateItem(item: ScheduleItem) {
		if (!(await leavePanel())) return;
		const { dayId } = item;
		// Der Stand von jetzt, nicht der beim Öffnen; eine Teilfahrt wird eine ganze Fahrt
		const now = items.find((i) => i.id === item.id) ?? item;
		const draft = { ...now, title: splitBase(now.title), splitId: null };
		panel = { key: ++panelKey, item: null, dayId, time: null, draft, copy: true };
		navigate({ offen: null });
	}
	function closeItem() {
		panel = null;
		navigate({ offen: null });
	}
	useOpen(
		() => items.filter((i) => i.dayId === selectedDayId),
		() => panel?.item?.id,
		(item) => openItem(item)
	);

	async function removeItem(id: number) {
		const split = items.find((i) => i.id === id)?.splitId;
		const parts = split != null ? items.filter((i) => i.splitId === split).length : 1;
		let all = false;
		if (parts > 1) {
			const answer = await choiceDialog({
				title: 'Aufgeteilte Fahrt löschen',
				text: `Diese Fahrt ist eine von ${parts} Teilfahrten. Alle ${parts} löschen oder nur diese? Gelöschtes lässt sich 30 Tage lang aus dem Papierkorb zurückholen.`,
				confirmLabel: `Alle ${parts} löschen`,
				altLabel: 'Nur diese',
				danger: true
			});
			if (!answer) return;
			all = answer === true;
		} else if (
			!(await confirmDialog({
				title: 'Diesen Programmpunkt löschen?',
				text: '30 Tage lang lässt er sich aus dem Papierkorb zurückholen.',
				confirmLabel: 'Löschen',
				danger: true
			}))
		)
			return;
		if (!(await act(() => client.mutate.deleteItem({ __args: { id, all } })))) return;
		closeItem();
		await loadItems();
	}
</script>

<PageHead
	help="ablauf"
	title="Ablaufplan"
	text="Der zentrale Masterplan. Jede Person bekommt daraus ihren eigenen Auszug."
	{live}
>
	{#if selectedDay}
		<Segmented
			label="Ansicht"
			compact
			value={layout}
			options={[
				{ id: 'list', label: 'Liste', icon: 'ph-list-bullets' },
				{ id: 'calendar', label: 'Kalender', icon: 'ph-calendar-dot' }
			]}
			onchange={(v) => {
				localStorage.setItem('ablauf-ansicht', v);
				navigate({ ansicht: v === 'calendar' ? 'kalender' : 'liste' });
			}}
		/>
		{#if canEdit && eventId}<MoreMenu kind="item" {eventId} onRestored={loadItems} />{/if}
		{#if canEdit}
			<button class="btn btn-primary btn-sm" onclick={() => openItem(null)}>
				<i class="ph-bold ph-plus" aria-hidden="true"></i> Programmpunkt
			</button>
		{/if}
	{/if}
</PageHead>

{#if !eventId}
	<p class="text-base-content/70 text-sm">Wähle zuerst links eine Veranstaltung.</p>
{:else}
	<div class="flex flex-col gap-4">
		<div class="day-strip bg-base-100 flex items-stretch gap-2">
			<div class="min-w-0 flex-1">
				<DayTabs {days} bind:selectedId={() => selectedDayId, selectDay} />
			</div>
			{#if canEdit && days.length}
				<button
					class="btn btn-outline btn-sm h-auto"
					onclick={() => openDay(null)}
					title="Neuen Tag anlegen"
				>
					<i class="ph-bold ph-plus" aria-hidden="true"></i> Tag
				</button>
			{/if}
		</div>

		{#if !selectedDay}
			<div class="bg-base-200 flex flex-col items-start gap-3 p-6">
				<p>
					{canEdit
						? 'Noch gibt es keine Tage. Lege den ersten an oder importiere einen Masterplan unter „Veranstaltungen & Daten“.'
						: 'Noch keine Tage angelegt.'}
				</p>
				{#if canEdit}<button class="btn btn-primary btn-sm" onclick={() => openDay(null)}>
						Tag anlegen
					</button>{/if}
			</div>
		{:else}
			<div class="flex flex-wrap items-center gap-x-3 gap-y-2">
				<h2 class="text-xl font-bold">{selectedDay.label}</h2>
				<span class="text-base-content/70 text-sm">
					{filtered && !split ? `${shownItems.length} von ${items.length}` : items.length}
					{items.length === 1 ? 'Programmpunkt' : 'Programmpunkte'}
				</span>
				<!-- Auf dem Handy beginnt hier eine neue Zeile, sonst rückt die Suche nach rechts. -->
				<span class="basis-full sm:flex-1 sm:basis-0"></span>
				{#if selectedDay.date === todayISO() && layout === 'list'}<a
						class="btn btn-ghost btn-sm shrink-0"
						href="#jetzt"
						onclick={(e) => {
							e.preventDefault();
							document
								.getElementById('jetzt')
								?.scrollIntoView({ block: 'center', behavior: 'smooth' });
						}}
					>
						Zu jetzt
					</a>{/if}
				{#if !split}
					<PersonFilter
						{options}
						bind:picked={() => picked, setFilter}
						bind:query
						hint={countOf}
						placeholder="Programmpunkt, Ort, Person, Fahrzeug"
					/>
				{/if}
				{#if canEdit}
					<Menu label="Aktionen für diesen Tag">
						{#snippet trigger()}Tag <i class="ph-bold ph-caret-down text-xs" aria-hidden="true"
							></i>{/snippet}
						<li>
							<button onclick={() => openDay(selectedDay)}>Tagesname und Datum ändern</button>
						</li>
						<li>
							<button onclick={() => togglePlanning(selectedDay!)}>
								{selectedDay.planning ? 'Planungsmodus ausschalten' : 'Planungsmodus einschalten'}
							</button>
						</li>
						<li>
							<button class="text-danger" onclick={() => removeDay(selectedDay!)}>
								Tag löschen
							</button>
						</li>
					</Menu>
				{/if}
			</div>

			{#if selectedDay.planning}
				<div role="status" class="bg-base-200 flex flex-wrap items-center gap-3 px-4 py-3 text-sm">
					<i class="ph-duotone ph-eye-slash" aria-hidden="true"></i>
					<span class="min-w-60 flex-1">
						<strong>Planungsmodus:</strong> Nur das Orga-Team sieht diesen Tag. In „Mein Plan“ fehlt er,
						und die Eingeteilten bekommen keine Slack-Nachrichten.
					</span>
					{#if canEdit}<button
							class="btn btn-outline btn-sm"
							onclick={() => togglePlanning(selectedDay!)}
						>
							Planungsmodus ausschalten
						</button>{/if}
				</div>
			{/if}
			{#if outdatedHere}
				<p role="status" class="bg-base-200 flex flex-wrap items-center gap-3 px-4 py-2.5 text-sm">
					<i class="ph-duotone ph-paper-plane-tilt" aria-hidden="true"></i>
					<span class="min-w-60 flex-1">
						<strong>
							{outdatedHere === 1 ? 'Eine Person hat' : `${outdatedHere} Personen haben`} einen veralteten
							Plan.
						</strong> Seit dem letzten Slack-Versand hat sich an diesem Tag etwas geändert.
					</span>
					<a class="btn btn-outline btn-sm" href="/versand?event={eventId}&tag={selectedDayId}">
						Zum Slack-Versand
					</a>
				</p>
			{/if}
			{#if allWarnings.length}
				<details
					data-tour="warnungen"
					class="{warnings.length ? 'bg-warning/15' : 'bg-base-200'} px-4 py-3 text-sm"
				>
					<summary class="cursor-pointer {warnings.length ? 'font-bold' : ''}">
						{#if warnings.length}<i class="ph-fill ph-warning text-caution" aria-hidden="true"></i>
							{warningTitle} an diesem Tag{:else}Warnungen an diesem Tag stummgeschaltet{/if}
					</summary>
					<div class="mt-3 flex flex-col gap-3">
						<WarningList
							{sections}
							{muted}
							onUnmute={canAddVehicle ? (key) => mute([key], false) : undefined}
						>
							{#snippet row(w)}
								{@const solutions = canEdit ? fixes(w) : []}
								{@const open = solving === w.keys[0] && solutions.length > 0}
								<li>
									<div class="flex flex-wrap items-start gap-x-3 gap-y-1.5 py-1">
										<span class="min-w-60 flex-1">
											{#each w.parts as part, pi (pi)}
												{@const linked =
													typeof part !== 'string' &&
													'itemId' in part &&
													items.find((i) => i.id === part.itemId)}
												{#if linked}<a class="link link-hover font-semibold" {...itemLink(linked)}>
														{(part as { text: string }).text}
													</a>{:else}{typeof part === 'string' ? part : part.text}{/if}
											{/each}
										</span>
										{#if solutions.length}<button
												class="btn btn-outline btn-xs"
												aria-expanded={open}
												onclick={() => (solving = open ? null : w.keys[0])}
											>
												Lösen <i
													class="ph-bold ph-caret-down text-xs transition-transform motion-reduce:transition-none {open
														? 'rotate-180'
														: ''}"
													aria-hidden="true"
												></i>
											</button>{/if}
										<button
											class="btn btn-ghost btn-xs"
											onclick={() => compare(w)}
											title="Im Kalender nebeneinander ansehen"
										>
											Öffnen
										</button>
										{#if canAddVehicle}<button
												class="btn btn-ghost btn-xs btn-square"
												onclick={() => mute(w.keys, true)}
												title="Stummschalten"
												aria-label="Diese Warnung stummschalten"
											>
												<i class="ph-duotone ph-bell-slash" aria-hidden="true"></i>
											</button>{/if}
									</div>
									{#if open}<div
											transition:slide={{ duration: prefersReducedMotion.current ? 0 : 180 }}
										>
											<WarningFixes
												fixes={solutions}
												items={[
													...new Set([
														...itemsOf(w, items),
														...items.filter((i) => solutions.some((f) => f.itemId === i.id))
													])
												]}
												link={itemLink}
												onApply={applyFix}
											/>
										</div>{/if}
								</li>
							{/snippet}
						</WarningList>
					</div>
				</details>
			{/if}

			{#if loadingItems}
				<span class="loading loading-spinner loading-sm" aria-label="Lädt"></span>
			{:else}
				{@const empty = query.trim()
					? `Nichts gefunden für „${query.trim()}“.`
					: picked.length
						? 'An diesem Tag passt kein Programmpunkt zum Filter.'
						: undefined}
				{#if !items.length && !split && !empty}
					<MascotNote who="agenda" quip="Mein Klemmbrett ist leer. So leicht war es noch nie.">
						{canEdit
							? 'Noch keine Programmpunkte. Lege oben rechts den ersten an.'
							: 'Noch keine Programmpunkte für diesen Tag.'}
					</MascotNote>
				{:else if layout === 'list'}
					<ScheduleList
						items={shownItems}
						date={selectedDay.date}
						{people}
						{groups}
						{warned}
						openId={panel?.item?.id}
						emptyMessage={empty}
						onOpen={openItem}
					/>
				{:else}
					<CalendarView
						items={shownItems}
						all={items}
						{split}
						date={selectedDay.date}
						{people}
						{groups}
						{locations}
						{vehicles}
						{warned}
						openId={panel?.item?.id}
						emptyMessage={empty}
						onOpen={openItem}
						onCreate={canEdit ? (time, end) => openItem(null, time, end) : undefined}
						onMove={canEdit ? moveItem : undefined}
					/>
				{/if}
			{/if}
		{/if}
	</div>
{/if}

{#if dayForm}
	<SidePanel
		title={dayForm.id == null ? 'Neuer Tag' : 'Tag ändern'}
		dirty={dayDirty}
		onClose={() => (dayForm = null)}
	>
		<label class="flex flex-col gap-1">
			<span class="text-sm font-bold">Tagesname</span>
			<input
				class="input w-full"
				placeholder="z. B. Konferenz Freitag"
				bind:value={dayForm.label}
				data-autofocus
				onkeydown={(e) => e.key === 'Enter' && saveDay()}
			/>
		</label>
		<label class="flex flex-col gap-1">
			<span class="text-sm font-bold">
				Datum <span class="text-base-content/70 font-normal">(optional)</span>
			</span>
			<input type="date" class="input w-full" bind:value={dayForm.date} />
			<span class="text-base-content/70 text-sm">
				Ohne Datum gibt es kein „Heute“, keine Prüfung der Anwesenheit und keine Nachrichten zu
				Fahrten.
			</span>
		</label>
		{#snippet footer()}
			<button
				class="btn btn-primary ml-auto"
				onclick={saveDay}
				disabled={savingDay || !dayForm?.label.trim()}
			>
				{dayForm?.id == null ? 'Tag anlegen' : 'Speichern'}
			</button>
		{/snippet}
	</SidePanel>
{/if}

{#if panel}
	{#key panel.key}
		{#if canEdit}
			<ItemPanel
				item={panel.item}
				newTime={panel.time}
				newEndTime={panel.endTime}
				draft={panel.draft}
				copy={panel.copy}
				splitNow={panel.splitNow}
				dayId={panel.dayId}
				{days}
				dayItems={items}
				{plan}
				{people}
				{groups}
				{locations}
				{canAddVehicle}
				onClose={closeItem}
				onSaved={loadItems}
				onDelete={removeItem}
				onDuplicate={duplicateItem}
			/>
		{:else if panel.item}
			<ItemDetails
				item={panel.item}
				date={selectedDay?.date ?? null}
				{people}
				{locations}
				onClose={closeItem}
			/>
		{/if}
	{/key}
{/if}
