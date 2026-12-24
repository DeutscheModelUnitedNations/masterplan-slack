<!--
	Seitenpanel „Programmpunkt bearbeiten / neu“ - genutzt im Ablaufplan und (Stift) im Lagebild.
	Liest seine Startwerte einmal beim Öffnen; nach dem Speichern onSaved, dann schließen.
-->
<script lang="ts">
	import { toast } from 'svelte-sonner';
	import { KINDS, type ItemKind } from '#lib/dayGrid.ts';
	import { fetchItems, isoDate } from '#lib/api/schedule.ts';
	import { ask, change } from '#lib/api/raw.ts';
	import { tick } from 'svelte';
	import { untrack } from 'svelte';
	import {
		vehicleLabel,
		type Group,
		type Location,
		type Person,
		type ScheduleDay,
		type ScheduleItem,
		type Vehicle,
		seatsLabel
	} from '#lib/types.ts';
	import LocationMap from './LocationMap.svelte';
	import LocationPicker from './LocationPicker.svelte';
	import PeoplePicker from './PeoplePicker.svelte';
	import Segmented from './Segmented.svelte';
	import History from './History.svelte';
	import SidePanel from './SidePanel.svelte';
	import SplitTrip from './SplitTrip.svelte';
	import { choresByPerson, suggestPeople, type Chore } from '#lib/chores.ts';
	import { confirmDialog } from '#lib/utils/dialogs.svelte.ts';
	import { navigate } from '#lib/utils/url.svelte.ts';
	import { availability } from '#lib/presence.ts';
	import { count } from '#lib/utils/count.ts';
	import { parseMinutes, formatMinutes } from '#lib/utils/dates.ts';
	import { indexLocations, locationCoords, locationPath } from '#lib/locations.ts';
	import {
		driversLabel,
		DEFAULT_SHUTTLE_DETAIL,
		SHUTTLE_DETAILS,
		momentLabel,
		type ShuttleDetail,
		type VehicleTrip
	} from '#lib/shuttles.ts';
	import {
		busyAt,
		placesAt,
		splitSiblings,
		suggestVehicle,
		vehicleNote,
		type TripDraft
	} from '#lib/itemPanel.ts';
	import { offerSync } from '#lib/api/splitSync.ts';
	import { act } from '#lib/api/call.ts';
	import { fetchRoute, fetchVehicles, type Route } from '#lib/api/places.ts';
	import {
		describeChanges,
		mergeStates,
		stateOf,
		type ItemConflict,
		type ItemState,
		type Names
	} from '#lib/itemState.ts';

	let {
		item: opened,
		newTime = null,
		newEndTime = null,
		draft = null,
		copy = false,
		splitNow = false,
		dayId,
		days,
		dayItems,
		plan,
		people,
		groups,
		locations,
		canAddVehicle = false,
		onClose,
		onSaved,
		onDelete,
		onDuplicate
	}: {
		// null = neuer Programmpunkt
		item: ScheduleItem | null;
		// Vorgabe für „Von“ und „Bis“ bei einem neuen Punkt (im Kalender angeklickt oder aufgezogen)
		newTime?: string | null;
		newEndTime?: string | null;
		// Vorgaben für einen neuen Punkt, z. B. die vorausgefüllte Leerfahrt
		draft?: Partial<ScheduleItem> | null;
		// `draft` ist ein bestehender Punkt, der noch einmal angelegt wird: Die Tage werden ausdrücklich gewählt
		copy?: boolean;
		// Gleich mit „Auf Fahrzeuge aufteilen“ beginnen
		splitNow?: boolean;
		dayId: number;
		days: ScheduleDay[];
		// Punkte desselben Tags (für „sitzt schon in einem anderen Shuttle“)
		dayItems: ScheduleItem[];
		// Tagesbeginn je Person und Shuttles des Tages aus dem Lagebild (für „ist laut Lagebild woanders“)
		plan: { starts: Map<number, number | null>; shuttles: ScheduleItem[] } | null;
		people: Person[];
		groups: Group[];
		locations: Location[];
		// shuttles.edit: „+ Neues Fahrzeug“ anbieten (der Server verlangt es fürs Anlegen)
		canAddVehicle?: boolean;
		onClose: () => void;
		onSaved: () => void;
		// ohne = kein Löschen anbieten
		onDelete?: (id: number) => void;
		// ohne = kein Duplizieren anbieten
		onDuplicate?: (item: ScheduleItem) => void;
	} = $props();

	// Startwerte: der Punkt selbst, bei einem neuen die Vorgaben
	// Der bearbeitete Punkt; nach einem Zurücksetzen im Verlauf der neue Stand (reverted)
	let item = $state.raw(untrack(() => opened));
	const start = untrack(() => item ?? draft);
	let itemTime = $state(start?.time ?? untrack(() => newTime) ?? '');
	let itemEndTime = $state(start?.endTime ?? untrack(() => newEndTime) ?? '');
	let itemTimeNote = $state(start?.timeNote ?? '');
	let itemTitle = $state(start?.title ?? '');
	let itemLocationId = $state<number | null>(start?.locationId ?? null);
	let itemShuttle = $state(start ? start.fromLocationId != null : false);
	let itemFromLocationId = $state<number | null>(start?.fromLocationId ?? null);
	let itemShuttleDetail = $state<ShuttleDetail>(start?.shuttleDetail ?? DEFAULT_SHUTTLE_DETAIL);
	let itemVehicleId = $state<number | null>(start?.vehicleId ?? null);
	let vehicles = $state<Vehicle[]>([]);
	// Einmal je Veranstaltung laden, sobald es ein Shuttle ist (nicht an vehicles hängen: leer bliebe es eine Schleife).
	let vehiclesOf: number | null = null;
	$effect(() => {
		const eventId = days[0]?.eventId;
		if (!itemShuttle || !eventId || vehiclesOf === eventId) return;
		vehiclesOf = eventId;
		Promise.all([
			fetchVehicles(eventId).then((v) => (vehicles = v)),
			ask<VehicleTrip[]>('vehicleTrips', { eventId }).then((t) => (allVehicleTrips = t))
		]).then(() => {
			if (splitNow) splitting = true;
		});
	});
	let allVehicleTrips = $state<VehicleTrip[]>([]);
	// Tage in Planung zählen nur für sich selbst
	const vehicleTrips = $derived(
		allVehicleTrips.filter((t) => !t.planning || isoDate(t.date) === (day?.date ?? null))
	);
	// Fahrt aufteilen: Teilfahrten derselben Aufteilung (gleicher Tag)
	let splitting = $state(false);
	let splitItem = $state<ScheduleItem | null>(null);
	const split = $derived(splitSiblings(dayItems, item));
	const siblings = $derived(split.siblings);
	const splitNo = $derived(split.no);
	async function openSibling(id: number) {
		if (
			dirty &&
			!(await confirmDialog({
				title: 'Änderungen verwerfen?',
				text: 'Diese Teilfahrt ist noch nicht gespeichert.',
				confirmLabel: 'Verwerfen',
				danger: true
			}))
		)
			return;
		saved = true;
		onClose();
		await tick();
		navigate({ offen: id });
	}
	const span = (t: VehicleTrip) => (t.endTime ? `${t.time}–${t.endTime}` : `ab ${t.time}`);
	const placeName = (id: number) => locationIndex.get(id)?.name ?? '?';
	function vehicleHint(id: number): string {
		const { busy, at, out } = vehicleNoteOf(id);
		return [
			out && 'nicht verfügbar',
			busy && `belegt ${span(busy)}`,
			at != null && `steht in ${placeName(at)}`
		]
			.filter(Boolean)
			.join(', ');
	}
	const vehicle = $derived(vehicles.find((v) => v.id === itemVehicleId) ?? null);
	// „+ Neues Fahrzeug“ in der Auswahl: kleines Formular, angelegt wird sofort (nicht erst beim Speichern)
	let newVehicle = $state<{ name: string; seats: number; plate: string } | null>(null);
	async function addVehicle() {
		const eventId = days[0]?.eventId;
		if (!newVehicle?.name.trim() || !eventId) return;
		const { name, seats, plate } = newVehicle;
		let id = 0;
		if (
			!(await act(
				async () =>
					(id = await change<number>('createVehicle', {
						eventId,
						name,
						seats: Number(seats),
						plate: plate || null
					}))
			))
		)
			return;
		// Direkt einfügen: eine gleiche Abfrage gleich danach liefert noch die alte Liste
		vehicles = [
			...vehicles,
			{
				id,
				eventId,
				name: name.trim(),
				seats: Number(seats),
				plate: plate.trim() || null,
				availableFrom: null,
				availableUntil: null,
				icon: 'van' as const
			}
		].sort((a, b) => a.name.localeCompare(b.name));
		newVehicle = null;
		// Erst wenn die Option im DOM steht, sonst bleibt die Auswahl leer
		await tick();
		itemVehicleId = id;
	}
	let itemDriverIds = $state<Set<number>>(new Set(start?.driverIds ?? []));
	let itemLeadIds = $state<Set<number>>(new Set(start?.responsibleIds ?? []));
	let itemTeamInfo = $state(start?.teamInfo ?? false);
	let itemInfo = $state(start?.info ?? false);
	let itemChore = $state(start?.chore ?? false);
	let itemNeeded = $state<number | null>(start?.needed ?? null);
	let itemPersonIds = $state<Set<number>>(new Set(start?.personIds ?? []));
	// Wiederkehrende Ereignisse: beim Neuanlegen zusaetzlich auf diesen Tagen anlegen.
	let repeatOnDayIds = $state<Set<number>>(new Set());
	// Beim Duplizieren gelten die Hinweise an den Personen für die gewählten Tage, nicht für den der Vorlage.
	let copyItems = $state.raw<ScheduleItem[]>([]);
	$effect(() => {
		if (!copy) return;
		let stale = false;
		const chosen = [...repeatOnDayIds];
		Promise.all(chosen.map((id) => (id === dayId ? dayItems : fetchItems(id, locations)))).then(
			(rows) => {
				if (!stale) copyItems = rows.flat();
			},
			() => {}
		);
		return () => {
			stale = true;
		};
	});
	const nearItems = $derived(copy ? copyItems : dayItems);
	const nearPlan = $derived(
		copy && !(repeatOnDayIds.size === 1 && repeatOnDayIds.has(dayId)) ? null : plan
	);

	// Termin, Aufgabe, Hinweis und Shuttle schließen sich aus.
	const kind = $derived(
		itemShuttle ? 'shuttle' : itemInfo ? 'info' : itemChore ? 'chore' : 'termin'
	);
	function setKind(next: ItemKind) {
		itemChore = next === 'chore';
		itemShuttle = next === 'shuttle';
		itemInfo = next === 'info';
	}

	function toggleRepeatDay(id: number) {
		const next = new Set(repeatOnDayIds);
		if (next.has(id)) next.delete(id);
		else next.add(id);
		repeatOnDayIds = next;
	}

	function togglePerson(id: number) {
		const next = new Set(itemPersonIds);
		if (next.has(id)) {
			next.delete(id);
			toggleDriver(id, false);
			toggleLead(id, false);
		} else next.add(id);
		itemPersonIds = next;
	}

	// Eine ganze Gruppe; wer rausfliegt, sitzt auch nicht mehr am Steuer.
	function setPeople(ids: number[], on: boolean) {
		const next = new Set(itemPersonIds);
		for (const id of ids) on ? next.add(id) : next.delete(id);
		itemPersonIds = next;
		itemDriverIds = new Set([...itemDriverIds].filter((id) => next.has(id)));
		itemLeadIds = new Set([...itemLeadIds].filter((id) => next.has(id)));
	}

	function toggleLead(id: number, on = !itemLeadIds.has(id)) {
		const next = new Set(itemLeadIds);
		if (on) next.add(id);
		else next.delete(id);
		itemLeadIds = next;
		if (on && !itemPersonIds.has(id)) itemPersonIds = new Set([...itemPersonIds, id]);
	}

	function toggleDriver(id: number, on = !itemDriverIds.has(id)) {
		const next = new Set(itemDriverIds);
		if (on) next.add(id);
		else next.delete(id);
		itemDriverIds = next;
		if (on && !itemPersonIds.has(id)) itemPersonIds = new Set([...itemPersonIds, id]);
	}

	// Wer ist am selben Tag zur gleichen Zeit schon bei einem anderen Termin oder in einem anderen Shuttle?
	const busy = $derived(
		busyAt(
			{
				id: item?.id ?? null,
				time: itemTime || null,
				endTime: itemEndTime || null,
				info: !itemShuttle && itemInfo,
				fromLocationId: itemShuttle ? (itemFromLocationId ?? -1) : null
			},
			nearItems
		)
	);
	const busyOf = (p: Person) =>
		(busy.get(p.id) ?? [])
			.map((o) => `${o.time}${o.endTime ? `–${o.endTime}` : ''} ${o.title}`)
			.join(', ');
	// Wer ist laut Plan zu Beginn am Ort (beim Shuttle: am Start), wer woanders? Für alle, nicht nur
	// Ausgewählte: der Hinweis hilft schon beim Auswählen; „Alle an diesem Ort“ hakt die einen an.
	const locationIndex = $derived(indexLocations(locations));
	const places = $derived(
		placesAt(
			nearPlan,
			people.map((p) => p.id),
			{
				itemId: item?.id ?? null,
				target: itemShuttle ? itemFromLocationId : itemLocationId,
				time: itemTime || null,
				shuttle: itemShuttle
			},
			locationIndex
		)
	);
	const elsewhere = $derived(places.elsewhere);
	const hereGroup = $derived<Group[]>(
		nearPlan &&
			parseMinutes(itemTime || null) != null &&
			(itemShuttle ? itemFromLocationId : itemLocationId) != null
			? [
					{
						id: -1,
						eventId: days[0]?.eventId ?? 0,
						name: 'Alle an diesem Ort',
						scope: 'event',
						personIds: places.here
					}
				]
			: []
	);
	const driverCount = $derived([...itemDriverIds].filter((id) => itemPersonIds.has(id)).length);
	const leadCount = $derived([...itemLeadIds].filter((id) => itemPersonIds.has(id)).length);

	// Ohne eigene Koordinate die des Eltern-Orts (Plenarsaal -> Landtag).
	let selectedCoords = $derived(
		itemLocationId != null ? locationCoords(itemLocationId, locationIndex) : null
	);
	const fromCoords = $derived(
		itemShuttle && itemFromLocationId != null
			? locationCoords(itemFromLocationId, locationIndex)
			: null
	);

	// Shuttle: Autoroute zwischen Start und Ziel (über den Server, OSRM) für Karte und Fahrtzeit.
	let route = $state<Route | null>(null);
	let routeState = $state<'idle' | 'loading' | 'none'>('idle');
	$effect(() => {
		const a = fromCoords;
		const b = selectedCoords;
		route = null;
		routeState = 'idle';
		if (!a || !b) return;
		let stale = false;
		routeState = 'loading';
		const timer = setTimeout(async () => {
			const r = await fetchRoute(a, b);
			if (stale) return;
			route = r;
			routeState = r ? 'idle' : 'none';
		}, 300);
		return () => {
			stale = true;
			clearTimeout(timer);
		};
	});
	const driveMinutes = $derived(route ? Math.max(1, Math.round(route.duration / 60)) : null);
	// „Bis“ = Abfahrt + Fahrtzeit, auf 5 Minuten aufgerundet.
	function takeEndTime() {
		const startMin = parseMinutes(itemTime || null);
		if (startMin == null || driveMinutes == null) return;
		// Nach Mitternacht: ein Ende vor dem Beginn gilt für den nächsten Tag
		itemEndTime = formatMinutes((Math.ceil((startMin + driveMinutes) / 5) * 5) % 1440);
	}

	// ---- Speichern mit Überschreibschutz (#lib/itemState) ----------------------
	// Der Stand, auf dem diese Bearbeitung aufsetzt.
	let base = $state.raw<ItemState | null>(untrack(() => item) && stateOf(start as ScheduleItem));
	let conflict = $state.raw<ItemConflict | null>(null);
	let saving = $state(false);

	const names: Names = {
		person: (id) => people.find((p) => p.id === id)?.name ?? '?',
		location: (id) => locationPath(id, locationIndex) ?? '?',
		day: (id) => days.find((d) => d.id === id)?.label ?? '?',
		vehicle: (id) => vehicles.find((v) => v.id === id)?.name ?? '?'
	};

	const mine = (): ItemState => ({
		dayId: base?.dayId ?? dayId,
		time: itemTime || null,
		endTime: itemEndTime || null,
		timeNote: itemTimeNote.trim() || null,
		title: itemTitle.trim(),
		locationId: itemLocationId,
		fromLocationId: itemShuttle ? itemFromLocationId : null,
		shuttleDetail: itemShuttleDetail,
		vehicleId: itemShuttle ? itemVehicleId : null,
		teamInfo: itemTeamInfo,
		info: !itemShuttle && itemInfo,
		chore: kind === 'chore',
		needed: kind === 'termin' || kind === 'chore' ? itemNeeded || null : null,
		people: [...itemPersonIds].map((id) => ({
			id,
			driver: itemShuttle && itemDriverIds.has(id),
			responsible: !itemShuttle && itemLeadIds.has(id)
		}))
	});

	// Ungespeichert? Verglichen wird mit dem Stand beim Öffnen (bzw. nach „Deren Stand laden“).
	const fingerprint = () => {
		const m = mine();
		return JSON.stringify([
			{ ...m, people: m.people.sort((a, b) => a.id - b.id) },
			[...repeatOnDayIds]
		]);
	};
	let clean = $state(untrack(fingerprint));
	let saved = $state(false);
	// Von Hand umgesetzt beim Aufteilen
	let splitTouched = $state(false);
	const dirty = $derived(!saved && (fingerprint() !== clean || (splitting && splitTouched)));

	function fill(s: ItemState) {
		itemTime = s.time ?? '';
		itemEndTime = s.endTime ?? '';
		itemTimeNote = s.timeNote ?? '';
		itemTitle = s.title;
		itemLocationId = s.locationId;
		itemShuttle = s.fromLocationId != null;
		itemFromLocationId = s.fromLocationId;
		itemShuttleDetail = s.shuttleDetail;
		itemVehicleId = s.vehicleId;
		itemTeamInfo = s.teamInfo;
		itemInfo = s.info;
		itemChore = s.chore;
		itemNeeded = s.needed;
		itemPersonIds = new Set(s.people.map((p) => p.id));
		itemDriverIds = new Set(s.people.filter((p) => p.driver).map((p) => p.id));
		itemLeadIds = new Set(s.people.filter((p) => p.responsible).map((p) => p.id));
	}

	// split: nach dem Speichern direkt aufteilen (auch bei einem neuen Punkt); der Stand für SplitTrip
	// kommt aus dem Formular, `item` ist dann veraltet bzw. fehlt.
	async function saveItem(split = false) {
		if (saving) return;
		saving = true;
		const state = mine();
		const before = base;
		const { dayId: onDay, ...input } = state;
		let result: ItemConflict | null = null;
		let id = item?.id ?? null;
		const ok = await act(async () => {
			if (item)
				result = await change<ItemConflict | null>('updateItem', {
					id: item.id,
					dayId: onDay,
					base,
					...input
				});
			else
				[id] = await change<number[]>('createItem', {
					dayIds: copy
						? [...repeatOnDayIds]
						: [onDay, ...[...repeatOnDayIds].filter((d) => d !== onDay)],
					...input
				});
		});
		saving = false;
		if (!ok) return;
		conflict = result;
		if (conflict) return;
		saved = true;
		if (copy) toast.success(`„${state.title}“ angelegt: ${chosenLabels}.`);
		if (item && before) await offerSync(item.id, siblings.length, before, state);
		onSaved();
		if (split && id != null) {
			const people = state.people;
			splitItem = {
				...(item ?? {}),
				id,
				title: state.title,
				vehicleId: state.vehicleId,
				personIds: people.map((p) => p.id),
				driverIds: people.filter((p) => p.driver).map((p) => p.id)
			} as ScheduleItem;
			splitting = true;
			return;
		}
		onClose();
	}

	const merge = $derived(
		conflict && base ? mergeStates(base, mine(), conflict.current, names) : null
	);
	function keepMine() {
		if (!merge || !conflict) return;
		const { merged } = merge;
		base = conflict.current;
		fill(merged);
		saveItem();
	}
	function takeTheirs() {
		if (!conflict) return;
		base = conflict.current;
		fill(conflict.current);
		clean = fingerprint();
		conflict = null;
		onSaved();
	}

	// Im Verlauf zurückgesetzt: neuen Stand holen und einfüllen. Er kann an einem anderen Tag liegen.
	async function reverted() {
		const id = item!.id;
		onSaved();
		await act(async () => {
			const here = base!.dayId;
			for (const day of [here, ...days.map((d) => d.id).filter((d) => d !== here)]) {
				const fresh = (await fetchItems(day, locations)).find((i) => i.id === id);
				if (!fresh) continue;
				item = fresh;
				base = stateOf(fresh);
				fill(base);
				clean = fingerprint();
				conflict = null;
				return;
			}
		});
	}

	const missingText = $derived(
		copy && !repeatOnDayIds.size
			? 'Wähle mindestens einen Tag.'
			: !itemTitle.trim()
				? 'Es fehlt noch der Name des Programmpunkts.'
				: itemShuttle && (itemFromLocationId == null || itemLocationId == null)
					? 'Ein Shuttle braucht Start und Ziel.'
					: !itemPersonIds.size
						? 'Es ist noch niemand eingeteilt.'
						: ''
	);
	const day = $derived(
		days.find((d) => d.id === (base?.dayId ?? (copy ? [...repeatOnDayIds][0] : null) ?? dayId))
	);
	const chosenLabels = $derived(
		days
			.filter((d) => repeatOnDayIds.has(d.id))
			.map((d) => d.label)
			.join(', ')
	);
	// Fahrzeug-Hinweise, Vorschlag und wer welches Fahrzeug zuletzt fuhr (#lib/itemPanel)
	const draftTrip = $derived<TripDraft>({
		id: item?.id ?? null,
		date: day?.date ?? null,
		time: itemTime || null,
		endTime: itemEndTime || null,
		fromLocationId: itemFromLocationId
	});
	const notes = $derived(
		new Map(vehicles.map((v) => [v.id, vehicleNote(v, vehicleTrips, draftTrip, locationIndex)]))
	);
	const vehicleNoteOf = (id: number) =>
		notes.get(id) ?? { busy: null, at: null, atStart: false, out: null, last: null };
	const suggestion = $derived(
		itemShuttle
			? suggestVehicle(
					vehicles,
					vehicleTrips,
					draftTrip,
					itemPersonIds.size,
					itemVehicleId,
					locationIndex
				)
			: null
	);
	// Aufgaben der Veranstaltung: Zahl neben dem Namen und „Personen vorschlagen“ (#lib/chores)
	let chores = $state<Chore[]>([]);
	$effect(() => {
		const eventId = days[0]?.eventId;
		if (kind === 'chore' && eventId)
			ask<Chore[]>('chores', { eventId }).then(
				(c) => (chores = c),
				() => {}
			);
	});
	const choresBy = $derived(choresByPerson(chores, item?.id ?? null));
	const choreCount = (id: number) => choresBy.get(id)?.length ?? 0;
	const lacking = $derived(Math.max(0, (itemNeeded ?? 0) - itemPersonIds.size));
	let proposed = $state<Person[] | null>(null);
	const propose = () =>
		(proposed = suggestPeople(people, lacking, {
			selected: itemPersonIds,
			count: choreCount,
			availability: availabilityOf,
			busy: busyOf
		}));
	// Eine andere Zeit oder Auswahl macht den Vorschlag hinfällig
	$effect(() => {
		void [itemTime, itemEndTime, itemPersonIds, lacking, kind];
		proposed = null;
	});
	const lastDrivers = $derived(
		new Map(vehicles.map((v) => [v.id, vehicleNoteOf(v.id).last?.driverIds ?? []]))
	);
	const dayLabel = $derived(day?.label ?? '');
	const availabilityOf = (p: Person) =>
		availability(p.presences, day?.date ?? null, itemTime || null, itemEndTime || null);
	// Selten Gebrauchtes ist zugeklappt; die Zeile nennt, was eingetragen ist, sonst was es dort gibt.
	const moreDays = $derived(!item && !copy && days.length > 1);
	const moreSet = $derived(
		[
			itemTeamInfo && 'Team-Info an',
			itemTimeNote.trim() && `„${itemTimeNote.trim()}“`,
			itemShuttle &&
				itemShuttleDetail !== DEFAULT_SHUTTLE_DETAIL &&
				SHUTTLE_DETAILS.find((d) => d.id === itemShuttleDetail)?.label,
			moreDays && repeatOnDayIds.size && `auch ${chosenLabels}`
		].filter(Boolean)
	);
	let mapOpen = $state(false);
	// Krone und Lenkrad bei nicht Eingeteilten: mit der Maus erst beim Drüberfahren, sonst lenken sie nur ab
	const QUIET =
		'opacity-50 pointer-fine:opacity-0 group-hover/person:opacity-100 focus-visible:opacity-100';
	const ABOUT: Record<ItemKind, string> = {
		termin: 'Die eingeteilten Personen müssen da sein.',
		chore: 'Spülen, Kochen und Ähnliches. Zählt mit, wer wie oft dran war.',
		info: 'Nur zur Info, niemand muss da sein. Löst keine Warnungen aus.',
		shuttle: 'Bringt die eingeteilten Personen von einem Ort zum anderen.'
	};
</script>

{#snippet time(label: string, optional: boolean)}
	<label class="flex min-w-0 flex-col gap-1">
		<span class="text-sm font-bold">
			{label}
			{#if optional}<span
					class="text-base-content/70 font-normal {itemShuttle ? 'max-[26rem]:hidden' : ''}"
				>
					(optional)
				</span>{/if}
		</span>
		{#if optional}<input class="input w-full" type="time" bind:value={itemEndTime} />
		{:else}<input class="input w-full" type="time" bind:value={itemTime} />{/if}
	</label>
{/snippet}

{#snippet map()}
	{#if selectedCoords}
		<details class="group/map" bind:open={mapOpen}>
			<summary
				class="text-base-content/75 hover:text-base-content mt-1 flex w-fit cursor-pointer list-none items-baseline gap-2 text-sm [&::-webkit-details-marker]:hidden"
			>
				<i
					class="ph-bold ph-caret-right w-2 text-[0.6rem] transition-transform group-open/map:rotate-90 motion-reduce:transition-none"
					aria-hidden="true"
				></i>
				Karte
			</summary>
			{#if mapOpen}
				<div class="mt-2">
					<LocationMap
						lat={selectedCoords.lat}
						lng={selectedCoords.lng}
						height="200px"
						from={fromCoords}
						line={route?.coordinates ?? null}
					/>
				</div>
			{/if}
		</details>
	{/if}
{/snippet}

{#snippet dayBoxes(list: ScheduleDay[])}
	<div class="mt-2 grid grid-cols-2 gap-x-4">
		{#each list as day (day.id)}
			<label class="flex min-h-9 cursor-pointer items-center gap-2 text-sm">
				<input
					type="checkbox"
					class="checkbox checkbox-sm checkbox-primary"
					checked={repeatOnDayIds.has(day.id)}
					onchange={() => toggleRepeatDay(day.id)}
				/>
				{day.label}
			</label>
		{/each}
	</div>
{/snippet}

<SidePanel
	title={item
		? 'Programmpunkt bearbeiten'
		: copy
			? 'Programmpunkt duplizieren'
			: 'Neuer Programmpunkt'}
	subtitle={copy ? chosenLabels : dayLabel}
	{dirty}
	{onClose}
>
	{#if splitting && (splitItem ?? item)}
		<SplitTrip
			item={(splitItem ?? item)!}
			{people}
			{groups}
			{vehicles}
			hint={vehicleHint}
			{lastDrivers}
			bind:touched={splitTouched}
			onCancel={() => (splitItem ? onClose() : (splitting = false))}
			onDone={() => ((saved = true), onSaved(), onClose())}
		/>
	{:else}
		{#if conflict && base && merge}
			<div role="alert" class="bg-warning/15 flex flex-col gap-2 px-4 py-3 text-sm">
				<p class="font-semibold">
					<i class="ph-fill ph-warning text-caution" aria-hidden="true"></i>
					Noch nicht gespeichert: {conflict.by ?? 'Jemand anderes'} hat diesen Programmpunkt inzwischen
					geändert{conflict.at
						? ` (${new Date(conflict.at).toLocaleTimeString('de-DE', { hour: '2-digit', minute: '2-digit' })} Uhr)`
						: ''}.
				</p>
				<ul class="list-disc pl-5">
					{#each describeChanges(base, conflict.current, names) as line, k (k)}<li>
							{line}
						</li>{/each}
				</ul>
				{#if merge.clashes.length}
					<p>
						<strong>Auch von dir geändert: {merge.clashes.join(', ')}.</strong> Wenn du speicherst, gilt
						dort deine Version.
					</p>
				{:else}
					<p>Das betrifft andere Angaben als deine. Wenn du speicherst, bleibt beides erhalten.</p>
				{/if}
				<div class="flex flex-wrap gap-2">
					<button class="btn btn-outline btn-sm" onclick={keepMine} disabled={saving}>
						Meine Änderungen trotzdem speichern
					</button>
					<button class="btn btn-sm" onclick={takeTheirs} disabled={saving}>
						Deren Stand laden
					</button>
				</div>
			</div>
		{/if}

		{#if copy}
			<fieldset class="bg-base-200 px-4 py-3">
				<legend class="float-left text-sm font-bold">An welchen Tagen anlegen?</legend>
				<div class="clear-both"></div>
				{@render dayBoxes(days)}
			</fieldset>
		{/if}

		<div class="flex flex-col gap-2">
			<Segmented
				label="Art"
				full
				value={kind}
				options={(Object.keys(KINDS) as ItemKind[]).map((id) => ({
					id,
					label: KINDS[id].name,
					color: KINDS[id].color
				}))}
				onchange={setKind}
			/>
			<p class="text-base-content/70 text-sm">{ABOUT[kind]}</p>
		</div>

		<label class="flex flex-col gap-1">
			<span class="text-sm font-bold">Programmpunkt</span>
			<input class="input w-full" bind:value={itemTitle} data-autofocus={item ? undefined : true} />
		</label>

		{#if itemShuttle}
			<!-- Die Fahrt als Strecke: links die Linie von Start zu Ziel, dazwischen die Fahrtzeit -->
			<div class="flex flex-col gap-2">
				<div
					class="grid grid-cols-[0.75rem_8rem_minmax(0,1fr)] gap-x-3 max-[26rem]:grid-cols-[0.75rem_6.75rem_minmax(0,1fr)] max-[26rem]:gap-x-2"
				>
					<span class="flex flex-col items-center" aria-hidden="true">
						<span class="mt-[2.375rem] size-3 shrink-0 rounded-full border-2 border-current"></span>
						<span class="border-base-content/40 w-0 flex-1 border-l-2"></span>
					</span>
					{@render time('Abfahrt', false)}
					<div class="flex min-w-0 flex-col gap-1">
						<span class="text-sm font-bold">Start</span>
						<LocationPicker
							{locations}
							bind:value={itemFromLocationId}
							placeholder="Start wählen"
							label="Start"
						/>
					</div>
					<span class="flex justify-center" aria-hidden="true">
						<span class="border-base-content/40 w-0 border-l-2"></span>
					</span>
					<div class="col-span-2 flex min-h-5 flex-col justify-center py-2">
						{#if fromCoords && selectedCoords}
							<div
								class="flex min-h-8 flex-wrap items-center gap-x-3 gap-y-1 text-sm"
								aria-live="polite"
							>
								{#if routeState === 'loading'}
									<span class="loading loading-spinner loading-xs"></span><span
										class="text-base-content/70"
									>
										Route wird berechnet…
									</span>
								{:else if route && driveMinutes != null}
									<span>
										Fahrtzeit ca. <strong>{driveMinutes} Min.</strong>, {(
											route.distance / 1000
										).toLocaleString('de-DE', { maximumFractionDigits: 1 })} km
									</span>
									{#if itemTime}
										<button
											type="button"
											class="btn btn-outline btn-xs"
											onclick={takeEndTime}
											title="Abfahrt + Fahrtzeit, auf 5 Minuten aufgerundet"
										>
											Als Ankunft übernehmen
										</button>
									{/if}
								{:else if routeState === 'none'}
									<span class="text-base-content/70">Keine Route gefunden.</span>
								{/if}
							</div>
						{:else if itemFromLocationId != null && itemLocationId != null}
							<p class="text-base-content/70 text-sm">
								Für Route und Fahrtzeit brauchen Start und Ziel eine Kartenposition (unter „Orte“).
							</p>
						{/if}
					</div>
					<span class="flex flex-col items-center" aria-hidden="true">
						<span class="border-base-content/40 h-[2.375rem] w-0 shrink-0 border-l-2"></span>
						<span class="size-3 shrink-0 rounded-full bg-current"></span>
					</span>
					{@render time('Ankunft', true)}
					<div class="flex min-w-0 flex-col gap-1">
						<span class="text-sm font-bold">Ziel</span>
						<LocationPicker
							{locations}
							bind:value={itemLocationId}
							noneLabel={null}
							placeholder="Ziel wählen"
							label="Ziel"
						/>
					</div>
				</div>
				{@render map()}
			</div>
		{:else}
			<div class="grid grid-cols-2 gap-3">
				{@render time('Von', false)}
				{@render time('Bis', true)}
			</div>
			<div class="flex flex-col gap-1">
				<span class="text-sm font-bold">
					Ort <span class="text-base-content/70 font-normal">(optional)</span>
				</span>
				<LocationPicker {locations} bind:value={itemLocationId} noneLabel="Kein Ort" label="Ort" />
				{@render map()}
			</div>
		{/if}

		{#if itemShuttle}
			<div class="flex flex-col gap-1">
				<label class="text-sm font-bold" for="item-vehicle">
					Fahrzeug <span class="text-base-content/70 font-normal">(optional)</span>
				</label>
				<select
					id="item-vehicle"
					class="select w-full"
					bind:value={
						() => (newVehicle ? -1 : itemVehicleId),
						(v) =>
							v === -1
								? (newVehicle = { name: '', seats: 8, plate: '' })
								: ((newVehicle = null), (itemVehicleId = v))
					}
				>
					<option value={null}>Kein Fahrzeug</option>
					{#each vehicles as v (v.id)}{@const hint = vehicleHint(v.id)}<option value={v.id}>
							{vehicleLabel(v)}, {seatsLabel(v.seats)}{hint ? ` (${hint})` : ''}
						</option>{/each}
					{#if canAddVehicle}<option value={-1}>+ Neues Fahrzeug …</option>{/if}
				</select>
				{#if newVehicle}
					<div
						class="bg-base-200 mt-1 grid grid-cols-[minmax(0,1fr)_4.5rem_minmax(0,0.8fr)] gap-2 p-3"
					>
						<!-- svelte-ignore a11y_autofocus -->
						<input
							class="input input-sm w-full"
							placeholder="Name, z. B. Bus 1"
							aria-label="Name des neuen Fahrzeugs"
							bind:value={newVehicle.name}
							autofocus
							onkeydown={(e) => e.key === 'Enter' && (e.preventDefault(), addVehicle())}
						/>
						<input
							class="input input-sm w-full"
							type="number"
							min="1"
							max="99"
							aria-label="Sitzplätze des neuen Fahrzeugs"
							bind:value={newVehicle.seats}
						/>
						<input
							class="input input-sm w-full"
							placeholder="Kennzeichen"
							aria-label="Kennzeichen des neuen Fahrzeugs"
							bind:value={newVehicle.plate}
						/>
						<div class="col-span-3 flex gap-2">
							<button
								type="button"
								class="btn btn-outline btn-sm"
								onclick={addVehicle}
								disabled={!newVehicle.name.trim()}
							>
								Fahrzeug anlegen
							</button>
							<button
								type="button"
								class="btn btn-ghost btn-sm"
								onclick={() => (newVehicle = null)}
							>
								Abbrechen
							</button>
						</div>
					</div>
				{/if}
				{#if vehicle}
					{@const note = vehicleNoteOf(vehicle.id)}
					{#if note.busy}<span class="text-caution text-sm" role="status">
							<i class="ph-fill ph-warning" aria-hidden="true"></i>
							{vehicle.name} ist zur gleichen Zeit verplant: {span(note.busy)} „{note.busy.title}“.
						</span>{/if}
					{#if note.out}<span class="text-caution text-sm" role="status">
							<i class="ph-fill ph-warning" aria-hidden="true"></i>
							{vehicle.name} ist {note.out === 'from'
								? `erst ab ${momentLabel(vehicle.availableFrom!)}`
								: `nur bis ${momentLabel(vehicle.availableUntil!)}`} verfügbar.
						</span>{/if}
					{#if note.at != null}<span class="text-caution text-sm" role="status">
							<i class="ph-fill ph-warning" aria-hidden="true"></i>
							{vehicle.name} steht laut Plan in {placeName(note.at)}, nicht am Start.
						</span>{/if}
				{/if}
				{#if vehicle && itemPersonIds.size > vehicle.seats}
					<span class="text-caution text-sm" role="status">
						<i class="ph-fill ph-warning" aria-hidden="true"></i> Überbucht: {itemPersonIds.size}
						Personen, {seatsLabel(vehicle.seats)}.
					</span>
				{/if}
				{#if suggestion && !newVehicle}
					{@const { v, n } = suggestion}
					<p class="mt-1 flex items-start justify-between gap-3 text-sm">
						<span>
							<i class="ph-duotone ph-lightbulb mr-1" aria-hidden="true"></i>Vorschlag:
							<strong>{v.name}</strong>, frei{n.atStart && itemFromLocationId != null
								? `, steht in ${placeName(itemFromLocationId)}`
								: ''}, {seatsLabel(v.seats)}
						</span>
						<button
							type="button"
							class="btn btn-outline btn-xs shrink-0"
							aria-label="{v.name} übernehmen"
							onclick={() => (itemVehicleId = v.id)}
						>
							Übernehmen
						</button>
					</p>
				{/if}
				{#if item && siblings.length}
					<p class="flex flex-wrap items-center gap-x-2 gap-y-1 text-sm">
						<span class="text-base-content/75">
							Teil {splitNo} von {siblings.length + 1}, die anderen:
						</span>
						{#each siblings as o (o.id)}<button
								type="button"
								class="link"
								onclick={() => openSibling(o.id)}
							>
								{o.time ?? ''}
								{o.vehicle?.name ?? o.title}
							</button>{/each}
					</p>
				{/if}
				{#if itemPersonIds.size > 1 && (item || repeatOnDayIds.size === (copy ? 1 : 0))}
					{@const pending = !item || dirty}
					<div class="mt-1">
						<button
							type="button"
							class="btn btn-sm {vehicle && itemPersonIds.size > vehicle.seats
								? 'btn-picked'
								: 'btn-outline'}"
							onclick={() => (pending ? saveItem(true) : (splitting = true))}
							disabled={saving || conflict != null || !!missingText}
						>
							<i class="ph-duotone ph-git-branch" aria-hidden="true"></i>
							{!item
								? 'Anlegen und aufteilen'
								: dirty
									? 'Speichern und aufteilen'
									: 'Auf Fahrzeuge aufteilen'}
						</button>
					</div>
				{/if}
			</div>
		{/if}

		<details class="group/more text-sm">
			<summary
				class="hover:text-base-content flex cursor-pointer list-none items-baseline gap-2 [&::-webkit-details-marker]:hidden"
			>
				<i
					class="ph-bold ph-caret-right w-2 text-[0.6rem] transition-transform group-open/more:rotate-90 motion-reduce:transition-none"
					aria-hidden="true"
				></i>
				<span class="shrink-0 font-bold">Weitere Angaben</span>
				<span
					class="min-w-0 truncate group-open/more:hidden {moreSet.length
						? ''
						: 'text-base-content/70'}"
				>
					{moreSet.length
						? moreSet.join(', ')
						: `Team-Info, Zeit-Hinweis${moreDays ? ', andere Tage' : ''}`}
				</span>
			</summary>
			<div class="mt-3 flex flex-col gap-4">
				<label class="flex cursor-pointer items-center gap-2">
					<input
						type="checkbox"
						class="checkbox checkbox-sm checkbox-primary"
						bind:checked={itemTeamInfo}
					/> Team-Info: Eingeteilte sehen, wer noch dabei ist
				</label>
				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">Zeit-Hinweis</span>
					<input
						class="input w-full"
						placeholder="z. B. danach, open end"
						bind:value={itemTimeNote}
					/>
				</label>
				{#if itemShuttle}
					<label class="flex flex-col gap-1">
						<span class="text-sm font-bold">Namen in der Slack-Nachricht</span>
						<select class="select w-full" bind:value={itemShuttleDetail}>
							{#each SHUTTLE_DETAILS as d (d.id)}<option value={d.id}>{d.label}</option>{/each}
						</select>
					</label>
				{/if}
				{#if moreDays}
					<fieldset>
						<legend class="font-bold">Auch an anderen Tagen anlegen</legend>
						{@render dayBoxes(days.filter((d) => d.id !== dayId))}
					</fieldset>
				{/if}
			</div>
		</details>

		<div class="border-base-300 flex flex-col gap-5 border-t pt-5">
			{#if kind === 'termin' || kind === 'chore'}
				<div class="flex flex-col gap-3 text-sm {proposed ? 'bg-base-200 px-4 py-3' : ''}">
					<div class="flex flex-wrap items-center gap-x-3 gap-y-2">
						<label class="font-bold" for="item-needed">
							Benötigte Personen <span class="text-base-content/70 font-normal">(optional)</span>
						</label>
						<input
							id="item-needed"
							class="input input-sm w-20"
							type="number"
							min="1"
							max="999"
							bind:value={itemNeeded}
						/>
						{#if lacking}<span class="text-caution" role="status">
								{lacking === 1
									? 'Es fehlt noch eine Person.'
									: `Es fehlen noch ${lacking} Personen.`}
							</span>{/if}
					</div>
					{#if kind === 'chore' && !itemNeeded}
						<p class="text-base-content/75">
							Mit einer Zahl schlägt die App vor, wer da und frei ist und am seltensten dran war.
						</p>
					{:else if kind === 'chore' && lacking && !proposed}
						<div class="flex flex-wrap items-center gap-x-3 gap-y-1">
							<button type="button" class="btn btn-outline btn-sm" onclick={propose}>
								{lacking === 1 ? 'Person vorschlagen' : `${lacking} Personen vorschlagen`}
							</button>
							{#if !itemTime}<span class="text-base-content/75">
									Ohne Uhrzeit ist unklar, wer frei ist.
								</span>{/if}
						</div>
					{/if}
					{#if proposed}
						<div role="status">
							{#if !proposed.length}
								<p>Zu dieser Zeit ist niemand sonst da und frei.</p>
							{:else}
								<ul class="flex flex-col gap-0.5">
									{#each proposed as p (p.id)}<li>
											<strong>{p.name}</strong>, bisher {choreCount(p.id)}× dran
										</li>{/each}
								</ul>
								{#if proposed.length < lacking}<p class="mt-1">
										Mehr sind zu dieser Zeit nicht da und frei.
									</p>{/if}
							{/if}
						</div>
						{#if proposed.length}
							<div class="flex gap-2">
								<button
									type="button"
									class="btn btn-primary btn-sm"
									onclick={() =>
										setPeople(
											proposed!.map((p) => p.id),
											true
										)}
								>
									Einteilen
								</button>
								<button
									type="button"
									class="btn btn-ghost btn-sm"
									onclick={() => (proposed = null)}
								>
									Verwerfen
								</button>
							</div>
						{/if}
					{/if}
				</div>
			{/if}
			<PeoplePicker
				{people}
				groups={[...hereGroup, ...groups]}
				selected={itemPersonIds}
				onToggle={togglePerson}
				onSet={setPeople}
				{availabilityOf}
				{busyOf}
				summary={itemShuttle
					? `${driversLabel(driverCount)}, ${itemPersonIds.size - driverCount} Mitfahrende${vehicle ? `, ${itemPersonIds.size} von ${count(vehicle.seats, 'Platz', 'Plätzen')}` : ''}`
					: leadCount
						? `${leadCount} verantwortlich, ${itemPersonIds.size} eingeteilt`
						: undefined}
			>
				{#snippet extra(p)}
					{@const away = elsewhere.get(p.id)}
					{#if kind === 'chore'}<span
							class="text-base-content/70 text-xs tabular-nums"
							title="Andere Aufgaben in dieser Veranstaltung"
						>
							{choreCount(p.id)}×{' '}<span class="sr-only">schon dran</span>
						</span>{/if}
					{#if item?.addedIds.includes(p.id)}<i
							role="img"
							class="ph-bold ph-plus text-sm opacity-70"
							title="nachträglich hinzugefügt"
							aria-label="nachträglich hinzugefügt"
						></i>{/if}
					{#if away != null && availabilityOf(p) !== 'away'}
						<i
							role="img"
							class="ph-duotone ph-map-pin text-caution text-sm"
							title="Ist laut Plan dann in {locationPath(away, locationIndex)}"
							aria-label="Ist laut Plan dann in {locationPath(away, locationIndex)}"
						></i>
					{/if}
					{#if itemShuttle}
						<button
							type="button"
							class="btn btn-sm btn-square {itemDriverIds.has(p.id)
								? p.noDriving
									? 'btn-error'
									: 'btn-picked'
								: p.noDriving
									? 'btn-ghost text-error'
									: `btn-ghost ${itemPersonIds.has(p.id) ? 'opacity-50' : QUIET}`}"
							title={p.noDriving ? 'Kann/Will nicht fahren' : 'Fährt bei dieser Fahrt'}
							aria-label="{p.name} fährt{p.noDriving ? ' (kann/will nicht fahren)' : ''}"
							aria-pressed={itemDriverIds.has(p.id)}
							onclick={() => toggleDriver(p.id)}
						>
							<i
								class="{itemDriverIds.has(p.id) ? 'ph-fill' : 'ph-duotone'} ph-steering-wheel"
								aria-hidden="true"
							></i>
						</button>
					{:else}
						<button
							type="button"
							class="btn btn-sm btn-square {itemLeadIds.has(p.id)
								? 'btn-picked'
								: `btn-ghost ${itemPersonIds.has(p.id) ? 'opacity-50' : QUIET}`}"
							title="Verantwortlich"
							aria-label="{p.name} ist verantwortlich"
							aria-pressed={itemLeadIds.has(p.id)}
							onclick={() => toggleLead(p.id)}
						>
							<i
								class="{itemLeadIds.has(p.id) ? 'ph-fill' : 'ph-duotone'} ph-crown"
								aria-hidden="true"
							></i>
						</button>
					{/if}
				{/snippet}
			</PeoplePicker>
		</div>
		{#if item}<History kind="item" id={item.id} unsaved={dirty} onReverted={reverted} />{/if}
	{/if}

	{#snippet footer()}
		{#if splitting}{:else}
			{#if item && onDelete}
				<button
					type="button"
					class="btn btn-ghost btn-sm text-danger"
					onclick={() => onDelete(item!.id)}
				>
					Löschen
				</button>
			{/if}
			{#if item && onDuplicate}
				<button type="button" class="btn btn-ghost btn-sm" onclick={() => onDuplicate(item!)}>
					Duplizieren
				</button>
			{/if}
			{#if missingText}<span class="text-base-content/70 ml-auto text-right text-xs">
					{missingText}
				</span>{/if}
			<button
				type="button"
				class="btn btn-primary {missingText ? '' : 'ml-auto'}"
				onclick={() => saveItem()}
				disabled={saving || conflict != null || !!missingText}
			>
				{#if saving}<span class="loading loading-spinner loading-sm"></span>{/if}
				{item ? 'Speichern' : 'Anlegen'}
			</button>
		{/if}
	{/snippet}
</SidePanel>
