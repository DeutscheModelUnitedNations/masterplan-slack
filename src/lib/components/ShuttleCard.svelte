<!--
	Ein Shuttle zum Abhaken: Status, „losgefahren“/„angekommen“ (mit Zurücknehmen), Mitfahrende mit
	„nicht mitgefahren“ und „Person hinzufügen“. Was angezeigt wird, folgt der Rolle - der Server prüft
	dasselbe noch einmal: alle Eingeteilten dürfen das, Personen entfernen nur mit shuttles.edit.
-->
<script lang="ts">
	import { KINDS } from '#lib/dayGrid.ts';
	import FilterLink from './FilterLink.svelte';
	import VehicleIcon from './VehicleIcon.svelte';
	import { ask } from '#lib/api/raw.ts';
	import { client } from '#lib/api/rumbleClient/client.ts';
	import { toast } from 'svelte-sonner';
	import { act } from '#lib/api/call.ts';
	import { routeUrls } from '#lib/locations.ts';
	import { canTest, type MessageKind } from '#lib/shuttleSlack.ts';
	import { DELAYS, delayText } from '#lib/shuttles.ts';
	import { timeLabel, vehicleLabel, type ScheduleItem } from '#lib/types.ts';

	let {
		item,
		myPersonId = null,
		editor = false,
		onChange,
		compact = false,
		slackTest = false,
		onEdit
	}: {
		item: ScheduleItem;
		myPersonId?: number | null;
		editor?: boolean;
		onChange: () => void;
		// ohne Kopfzeile (Zeit, Route, Status) - wenn die schon drumherum steht, z.B. im Fahrplan
		compact?: boolean;
		// Slack steht auf „nur Test-Channel“: Nachrichten von Hand auslösen
		slackTest?: boolean;
		// nur mit schedule.edit: Stift öffnet den Programmpunkt im Seitenpanel
		onEdit?: () => void;
	} = $props();

	const member = $derived(editor || (myPersonId != null && item.personIds.includes(myPersonId)));
	const clock = (d: Date | string) =>
		new Date(d).toLocaleTimeString('de-DE', { hour: '2-digit', minute: '2-digit' });

	let roster = $state<
		{ id: number; name: string; busy: string | null; absent: boolean; noDriving: boolean }[] | null
	>(null);
	let open = $state(false);
	let addName = $state('');
	const nameOf = $derived(new Map((roster ?? []).map((p) => [p.id, p.name])));
	const noDriving = $derived(new Set((roster ?? []).filter((p) => p.noDriving).map((p) => p.id)));
	const absent = $derived(new Set((roster ?? []).filter((p) => p.absent).map((p) => p.id)));
	// Abwesende ganz unten
	const candidates = $derived(
		(roster ?? [])
			.filter((p) => !item.personIds.includes(p.id))
			.sort((a, b) => Number(a.absent) - Number(b.absent))
	);

	async function loadRoster() {
		roster = await ask<typeof roster>('shuttlePeople', { itemId: item.id });
	}
	$effect(() => {
		if (open && member && !roster) loadRoster();
	});

	async function run(work: () => Promise<unknown>) {
		if (await act(work)) onChange();
	}
	const departed = (on: boolean) =>
		run(() => client.mutate.setShuttleDeparted({ __args: { itemId: item.id, departed: on } }));
	const arrived = (on: boolean) =>
		run(() => client.mutate.setShuttleArrived({ __args: { itemId: item.id, arrived: on } }));
	const delay = (minutes: number) =>
		run(() => client.mutate.setShuttleDelay({ __args: { itemId: item.id, minutes } }));
	const missed = (personId: number, on: boolean) =>
		run(() =>
			client.mutate.setShuttleMissed({ __args: { itemId: item.id, personId, missed: on } })
		);
	const TESTS: { kind: MessageKind; label: string; hint: string }[] = [
		{ kind: 'trip', label: 'Fahrt-Nachricht', hint: '' },
		{
			kind: 'late_departure',
			label: 'Erinnerung Abfahrt',
			hint: 'Nur solange die Fahrt noch nicht losgefahren ist'
		},
		{
			kind: 'late_arrival',
			label: 'Erinnerung Ankunft',
			hint: 'Nur während die Fahrt unterwegs ist'
		}
	];
	let sending = $state<MessageKind | null>(null);
	let sentKind = $state<MessageKind | null>(null);
	async function test(kind: MessageKind) {
		sending = kind;
		sentKind = null;
		if (await act(() => client.mutate.sendShuttleTest({ __args: { itemId: item.id, kind } })))
			sentKind = kind;
		sending = null;
	}
	const passengerSet = (personId: number, assigned: boolean) =>
		run(async () => {
			await client.mutate.setShuttlePassenger({ __args: { itemId: item.id, personId, assigned } });
			await loadRoster();
		});

	function add() {
		const person = candidates.find((p) => p.name.toLowerCase() === addName.trim().toLowerCase());
		if (!person) return void toast.error('Diese Person gibt es im Jahrgang nicht.');
		addName = '';
		if (person.absent)
			toast.warning(`${person.name} ist laut Anwesenheit während dieser Fahrt nicht da.`);
		passengerSet(person.id, true);
	}

	const drivers = $derived(item.driverIds.length);

	// Ziel für „Route starten“. Apple Maps nur auf Apple-Geräten anbieten (iPadOS meldet sich als Macintosh).
	const dest = $derived(routeUrls(item.location) ? item.location : null);
	// navigator gibt es erst im Browser (nach dem Hydrieren), deshalb kein $derived.
	// eslint-disable-next-line svelte/prefer-writable-derived
	let apple = $state(false);
	$effect(() => {
		apple = /iPhone|iPad|iPod|Macintosh/.test(navigator.userAgent);
	});
	const route = $derived(routeUrls(dest));
</script>

<article
	class="flex flex-col gap-3 {compact ? '' : 'bg-base-200 border-l-6 p-4'}"
	style:border-color={compact ? undefined : KINDS.shuttle.color}
>
	{#if compact}
		<span class="text-sm opacity-70">
			{item.title}{item.vehicle ? ` (${vehicleLabel(item.vehicle)})` : ''}: {drivers} am Steuer, {item
				.personIds.length - drivers} Mitfahrende{#if item.missedIds.length}, {item.missedIds.length} nicht
				mitgefahren{/if}{#if item.addedIds.length}, {item.addedIds.length} nachträglich dazu{/if}
		</span>
	{:else}
		<div class="flex flex-wrap items-start justify-between gap-2">
			<div class="flex flex-col">
				<span class="text-sm opacity-70">
					<strong>{timeLabel(item) || 'Ohne Uhrzeit'}</strong>
					{item.title}
				</span>
				<span class="text-lg font-bold">
					<i class="ph-duotone ph-van mr-1" aria-hidden="true"></i>{item.locationLabel}
				</span>
				{#if item.vehicle}<span class="text-sm">
						<VehicleIcon vehicle={item.vehicle} class="mr-1" /><FilterLink
							kind="f"
							id={item.vehicleId}
						>
							{vehicleLabel(item.vehicle)}
						</FilterLink>
					</span>{/if}
				<span class="text-sm opacity-70">
					{drivers} am Steuer, {item.personIds.length - drivers} Mitfahrende{#if item.missedIds.length},
						{item.missedIds.length} nicht mitgefahren{/if}{#if item.addedIds.length}, {item.addedIds
							.length} nachträglich dazu{/if}
				</span>
			</div>
			<div class="flex items-center gap-1">
				{#if item.arrivedAt}
					<span class="badge badge-success">Angekommen {clock(item.arrivedAt)}</span>
				{:else if item.departedAt}
					<span class="badge badge-warning">Unterwegs seit {clock(item.departedAt)}</span>
				{:else}
					<span class="text-sm">Noch nicht losgefahren</span>
				{/if}
				{#if onEdit}<button
						class="btn btn-ghost btn-sm btn-square"
						onclick={onEdit}
						aria-label="Fahrt bearbeiten"
						title="Fahrt bearbeiten"
					>
						<i class="ph-duotone ph-pencil-simple" aria-hidden="true"></i>
					</button>{/if}
			</div>
		</div>
	{/if}
	{#if dest}
		<div class="flex flex-wrap items-center gap-2 text-sm">
			<span class="opacity-70">
				<i class="ph-duotone ph-map-pin mr-1" aria-hidden="true"></i>Ziel: {dest.address ??
					dest.name}
			</span>
			{#if apple}
				<details class="dropdown">
					<summary class="btn btn-outline btn-xs">
						<i class="ph-duotone ph-navigation-arrow"></i> Route starten
					</summary>
					<ul class="menu dropdown-content bg-base-100 rounded-box z-10 w-48 p-2 shadow">
						<li>
							<a href={route?.apple} target="_blank" rel="noopener">
								<i class="ph-fill ph-apple-logo"></i> Apple Karten
							</a>
						</li>
						<li>
							<a href={route?.google} target="_blank" rel="noopener">
								<i class="ph-fill ph-google-logo"></i> Google Maps
							</a>
						</li>
					</ul>
				</details>
			{:else}
				<a class="btn btn-outline btn-xs" href={route?.google} target="_blank" rel="noopener">
					<i class="ph-duotone ph-navigation-arrow"></i> Route starten (Google Maps)
				</a>
			{/if}
		</div>
	{/if}

	{#if item.drivers?.length}<p class="text-sm">
			<span class="opacity-70">{item.drivers.length === 1 ? 'Fahrer*in' : 'Fahrer*innen'}:</span>
			<strong>{item.drivers.join(', ')}</strong>
		</p>{/if}
	{#if item.team?.length}<p class="text-sm">
			<span class="opacity-70">Mit</span>
			{item.team.join(', ')}
		</p>{/if}

	{#if member}
		<div class="flex flex-wrap gap-2">
			{#if !item.departedAt}
				<button
					class="btn {editor ? 'btn-outline' : 'btn-primary'} grow sm:grow-0"
					onclick={() => departed(true)}
				>
					<i class="ph-fill ph-play"></i> Losgefahren
				</button>
			{:else if !item.arrivedAt}
				<button
					class="btn {editor ? 'btn-outline' : 'btn-primary'} grow sm:grow-0"
					onclick={() => arrived(true)}
				>
					<i class="ph-duotone ph-flag-checkered"></i> Angekommen
				</button>
				<button class="btn btn-ghost btn-sm" onclick={() => departed(false)}>
					<i class="ph-bold ph-arrow-counter-clockwise"></i> Losgefahren zurücknehmen
				</button>
			{:else}
				<button class="btn btn-ghost btn-sm" onclick={() => arrived(false)}>
					<i class="ph-bold ph-arrow-counter-clockwise"></i> Ankunft zurücknehmen
				</button>
			{/if}
		</div>

		<details class="bg-base-100 p-3" bind:open>
			<summary class="cursor-pointer text-sm font-semibold">Mitfahrende</summary>
			{#if !roster}
				<span class="loading loading-spinner loading-xs"></span>
			{:else}
				<ul class="mt-2 flex flex-col gap-1">
					{#each item.personIds as id (id)}
						{@const isMissed = item.missedIds.includes(id)}
						<li class="flex items-center gap-2 text-sm">
							<span
								class="flex-1 truncate"
								class:line-through={isMissed}
								class:opacity-50={isMissed}
							>
								{#if item.driverIds.includes(id)}{@const no = noDriving.has(id)}<i
										role="img"
										class="ph-fill ph-steering-wheel mr-1 {no ? 'text-error' : ''}"
										title={no ? 'Fährt, kann/will aber nicht fahren' : 'Fährt'}
										aria-label={no ? 'Fährt, kann/will aber nicht fahren' : 'Fährt'}
									></i>{/if}<FilterLink kind="p" {id}>{nameOf.get(id) ?? `#${id}`}</FilterLink>
								{#if absent.has(id)}<span
										class="text-caution ml-1"
										title="Laut Anwesenheit während dieser Fahrt nicht da"
									>
										abwesend
									</span>{/if}
								{#if item.addedIds.includes(id)}<span
										class="badge badge-info badge-soft badge-xs ml-1"
										title="nachträglich über „Person hinzufügen“ dazugekommen"
									>
										+ nachträglich
									</span>{/if}
							</span>
							<button
								class="btn btn-xs {isMissed ? 'btn-warning' : 'btn-ghost'}"
								onclick={() => missed(id, !isMissed)}
								aria-pressed={isMissed}
							>
								{isMissed ? 'nicht mitgefahren' : 'nicht mitgefahren?'}
							</button>
							{#if editor}
								<button
									class="btn btn-ghost btn-xs text-danger"
									onclick={() => passengerSet(id, false)}
									aria-label="Aus dem Shuttle entfernen"
								>
									<i class="ph-bold ph-x"></i>
								</button>
							{/if}
						</li>
					{/each}
				</ul>
				<div class="mt-3 flex gap-2">
					<input
						class="input input-bordered input-sm min-w-0 flex-1"
						list="shuttle-people-{item.id}"
						placeholder="Person hinzufügen…"
						bind:value={addName}
						onkeydown={(e) => e.key === 'Enter' && add()}
					/>
					<datalist id="shuttle-people-{item.id}">
						{#each candidates as p (p.id)}<option value={p.name}>
								{p.absent ? 'abwesend' : p.busy ? `⚠ schon im Shuttle ${p.busy}` : ''}
							</option>{/each}
					</datalist>
					<button
						class="btn btn-outline btn-sm"
						onclick={add}
						disabled={!addName.trim()}
						aria-label="Hinzufügen"
					>
						<i class="ph-bold ph-plus"></i>
					</button>
				</div>
			{/if}
		</details>
	{/if}

	{#if member && !item.arrivedAt}
		<label class="flex flex-wrap items-center gap-2 text-sm">
			<span class="opacity-70">Verspätung</span>
			<select
				class="select select-bordered select-xs w-auto"
				value={item.delayMinutes}
				onchange={(e) => delay(Number((e.target as HTMLSelectElement).value))}
			>
				<option value={0}>keine</option>
				{#each DELAYS as m (m)}<option value={m}>{m} Minuten</option>{/each}
			</select>
			{#if delayText(item)}<span class="text-caution font-semibold">{delayText(item)}</span>{/if}
		</label>
	{:else if delayText(item)}
		<span class="text-caution text-sm font-semibold">Verspätung {delayText(item)}</span>
	{/if}

	{#if slackTest}
		<div
			class="border-base-300 flex flex-wrap items-center gap-2 border-t pt-3 text-sm"
			role="group"
			aria-label="Testnachricht senden"
		>
			<span class="opacity-70">
				<i class="ph-fill ph-slack-logo" aria-hidden="true"></i> In den Test-Channel:
			</span>
			{#each TESTS as t (t.kind)}
				{@const ok = canTest(item, t.kind)}
				<button
					class="btn btn-outline btn-xs"
					disabled={!ok || sending != null}
					title={ok ? undefined : t.hint}
					onclick={() => test(t.kind)}
				>
					{#if sending === t.kind}<span class="loading loading-spinner loading-xs"
						></span>{/if}{t.label}
				</button>
			{/each}
			{#if sentKind}<span class="text-success" role="status">
					<i class="ph-bold ph-check" aria-hidden="true"></i> gesendet
				</span>{/if}
		</div>
	{/if}
</article>
