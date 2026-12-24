<!--
	Druckansichten (als PDF über den Druckdialog des Browsers): ?event=…&art=ort|person|fahrzeug[&id=…].
	Fahrzeugpläne: ein Blatt je Tag (Fahrzeuge untereinander) oder mit &blatt=fahrzeug je Fahrzeug.
	Ohne id alle Blätter der Art, jedes auf eigener Seite. Was gelesen werden darf, entscheidet die API.
	Personen-Pläne lassen Tage im Planungsmodus weg, wie „Mein Plan“.
-->
<script lang="ts">
	import { page } from '$app/state';
	import { errorMessage } from '#lib/api/call.ts';
	import { fetchLocations, fetchPeople } from '#lib/api/places.ts';
	import { fetchDays, fetchItems } from '#lib/api/schedule.ts';
	import { client } from '#lib/api/rumbleClient/client.ts';
	import { descendantsOf, indexLocations, locationPath } from '#lib/locations.ts';
	import Segmented from '#lib/components/Segmented.svelte';
	import { isShuttle } from '#lib/shuttles.ts';
	import {
		eventLabel,
		timeLabel,
		type Event,
		type Location,
		type Person,
		type ScheduleDay,
		type ScheduleItem,
		seatsLabel
	} from '#lib/types.ts';

	type Kind = 'ort' | 'person' | 'fahrzeug';
	const KIND_TITLE: Record<Kind, string> = {
		ort: 'Raumpläne',
		person: 'Persönliche Pläne',
		fahrzeug: 'Fahrzeugpläne'
	};
	const eventId = Number(page.url.searchParams.get('event'));
	const kind = (page.url.searchParams.get('art') ?? 'ort') as Kind;
	let sheetPer = $state(page.url.searchParams.get('blatt') === 'fahrzeug' ? 'fahrzeug' : 'tag');
	const onlyId = Number(page.url.searchParams.get('id')) || null;

	type Row = { item: ScheduleItem; note: string };
	type Sheet = {
		key: number;
		title: string;
		subtitle: string;
		// Abschnitte: Tage, bei Fahrzeugplänen je Tag die Fahrzeuge
		parts: { key: number; title: string; note?: string; rows: Row[] }[];
	};

	let event = $state<Event | null>(null);
	type Loaded = {
		days: { day: ScheduleDay; items: ScheduleItem[] }[];
		locations: Location[];
		people: Person[];
	};
	let loaded = $state<Loaded | null>(null);
	// Abgewählte Tage (Auswahl über der Vorschau, nicht gedruckt)
	let skipped = $state<number[]>([]);
	const sheets = $derived(
		loaded
			? build(
					loaded.days.filter((d) => !skipped.includes(d.day.id)),
					loaded.locations,
					loaded.people
				)
			: null
	);
	let failed = $state('');

	const dayTitle = (d: ScheduleDay) =>
		d.date
			? `${d.label}, ${new Date(`${d.date}T00:00:00Z`).toLocaleDateString('de-DE', {
					weekday: 'short',
					day: '2-digit',
					month: '2-digit',
					timeZone: 'UTC'
				})}`
			: d.label;

	function build(
		days: { day: ScheduleDay; items: ScheduleItem[] }[],
		locations: Location[],
		people: Person[]
	): Sheet[] {
		const index = indexLocations(locations);
		const name = (id: number) => people.find((p) => p.id === id)?.name ?? '?';
		const names = (ids: number[]) => ids.map(name).sort((a, b) => a.localeCompare(b, 'de'));
		const sheet = (
			key: number,
			title: string,
			subtitle: string,
			pick: (i: ScheduleItem, d: ScheduleDay) => string | null
		): Sheet => ({
			key,
			title,
			subtitle,
			parts: days
				.map(({ day, items }) => ({
					key: day.id,
					title: dayTitle(day),
					rows: items.flatMap((item) => {
						const note = pick(item, day);
						return note == null ? [] : [{ item, note }];
					})
				}))
				.filter((d) => d.rows.length)
		});

		if (kind === 'ort')
			return locations
				.filter((l) => !onlyId || l.id === onlyId)
				.map((l) => {
					const here = descendantsOf(l.id, locations);
					return sheet(l.id, locationPath(l.id, index) ?? l.name, l.address ?? '', (i) => {
						const count = `${i.personIds.length} ${i.personIds.length === 1 ? 'Person' : 'Personen'}`;
						if (isShuttle(i)) {
							if (i.fromLocationId != null && here.has(i.fromLocationId))
								return `Abfahrt nach ${locationPath(i.locationId, index) ?? '?'} · ${count}`;
							if (i.locationId != null && here.has(i.locationId))
								return `Ankunft von ${locationPath(i.fromLocationId, index) ?? '?'} · ${count}`;
							return null;
						}
						if (i.locationId == null || !here.has(i.locationId)) return null;
						const room = i.locationId !== l.id ? `${index.get(i.locationId)?.name} · ` : '';
						return room + (i.info ? 'Hinweis' : count);
					});
				})
				.filter((s) => s.parts.length || onlyId);

		if (kind === 'person')
			return people
				.filter((p) => !onlyId || p.id === onlyId)
				.map((p) =>
					sheet(p.id, p.name, '', (i, d) => {
						if (d.planning || !i.personIds.includes(p.id)) return null;
						const role = i.driverIds.includes(p.id) ? 'Fahrer*in · ' : '';
						return role + (i.locationLabel ?? '');
					})
				)
				.filter((s) => s.parts.length || onlyId);

		const vehicles = new Map(
			days.flatMap((d) => d.items).flatMap((i) => (i.vehicle ? [[i.vehicle.id, i.vehicle]] : []))
		);
		const perVehicle = [...vehicles.values()]
			.filter((v) => !onlyId || v.id === onlyId)
			.sort((a, b) => a.name.localeCompare(b.name, 'de'))
			.map((v) =>
				sheet(v.id, v.name, [v.plate, seatsLabel(v.seats)].filter(Boolean).join(' · '), (i) => {
					if (i.vehicleId !== v.id) return null;
					const drivers = names(i.driverIds);
					const riders = names(i.personIds.filter((id) => !i.driverIds.includes(id)));
					return [
						i.locationLabel,
						drivers.length
							? `Fahrer*${drivers.length === 1 ? 'in' : 'innen'}: ${drivers.join(', ')}`
							: 'Noch ohne Fahrer*in',
						riders.length ? `Mit: ${riders.join(', ')}` : ''
					]
						.filter(Boolean)
						.join('\n');
				})
			);
		if (sheetPer === 'fahrzeug') return perVehicle;
		return days
			.map(({ day }) => ({
				key: day.id,
				title: dayTitle(day),
				subtitle: '',
				parts: perVehicle.flatMap((v) => {
					const rows = v.parts.find((p) => p.key === day.id)?.rows;
					return rows ? [{ key: v.key, title: v.title, note: v.subtitle, rows }] : [];
				})
			}))
			.filter((s) => s.parts.length);
	}

	async function load() {
		try {
			const [events, dayList, locations, people] = await Promise.all([
				client.query.events({
					id: true,
					editionId: true,
					project: true,
					year: true,
					kind: true,
					name: true
				}),
				fetchDays(eventId),
				fetchLocations(eventId),
				kind === 'ort' ? Promise.resolve([]) : fetchPeople(eventId)
			]);
			event = (events as Event[]).find((e) => e.id === eventId) ?? null;
			const days = await Promise.all(
				dayList.map(async (day) => ({ day, items: await fetchItems(day.id, locations) }))
			);
			loaded = { days, locations, people };
		} catch (e) {
			failed = errorMessage(e);
		}
	}
	load();
</script>

<svelte:head>
	<title>{KIND_TITLE[kind]}{event ? ` – ${eventLabel(event)}` : ''}</title>
</svelte:head>

<div class="druck" data-project={event?.project}>
	<div class="bg-base-200 flex flex-wrap items-center gap-4 px-6 py-4 print:hidden">
		<p class="flex-1">
			<strong>{KIND_TITLE[kind]}</strong>
			{#if sheets}· {sheets.length}
				{sheets.length === 1 ? 'Blatt' : 'Blätter'}, jedes auf eigener Seite.{/if}
			Im Druckdialog „Als PDF speichern“ wählen, um eine Datei zu bekommen.
		</p>
		<button
			class="btn btn-primary btn-sm"
			onclick={() => window.print()}
			disabled={!sheets?.length}
		>
			<i class="ph-duotone ph-printer" aria-hidden="true"></i> Drucken
		</button>
		{#if kind === 'fahrzeug'}
			<Segmented
				label="Ein Blatt je"
				bind:value={sheetPer}
				options={[
					{ id: 'tag', label: 'Ein Blatt je Tag' },
					{ id: 'fahrzeug', label: 'Ein Blatt je Fahrzeug' }
				]}
			/>
		{/if}
		{#if loaded && loaded.days.length > 1}
			<fieldset class="flex w-full flex-wrap items-center gap-x-4 gap-y-2">
				<legend class="sr-only">Tage</legend>
				<span class="text-sm font-bold" aria-hidden="true">Tage</span>
				{#each loaded.days as { day } (day.id)}
					<label class="flex items-center gap-2 text-sm">
						<input
							type="checkbox"
							class="checkbox checkbox-sm"
							checked={!skipped.includes(day.id)}
							onchange={(e) =>
								(skipped = e.currentTarget.checked
									? skipped.filter((id) => id !== day.id)
									: [...skipped, day.id])}
						/>
						{dayTitle(day)}
					</label>
				{/each}
			</fieldset>
		{/if}
	</div>

	{#if failed}
		<p class="text-danger p-6" role="alert">{failed}</p>
	{:else if !sheets}
		<p class="p-6"><span class="loading loading-spinner loading-sm"></span> Lädt …</p>
	{:else if !sheets.length}
		<p class="p-6">
			{kind === 'fahrzeug'
				? 'Noch keiner Fahrt ist ein Fahrzeug zugeteilt.'
				: kind === 'ort'
					? 'Noch kein Programmpunkt hat einen Ort.'
					: 'Noch niemand ist eingeteilt.'}
		</p>
	{/if}

	{#each sheets ?? [] as s (s.key)}
		<article class="blatt">
			<header>
				<img src="/maskottchen/agenda-kopf.png" alt="" class="agenda" />
				<span class="bg-accent block h-2 w-14 rounded-full" aria-hidden="true"></span>
				<p class="text-sm">{event ? eventLabel(event) : ''}</p>
				<h1>{s.title}</h1>
				{#if s.subtitle}<p class="text-sm">{s.subtitle}</p>{/if}
			</header>
			{#each s.parts as d (d.key)}
				<section>
					<h2>
						{d.title}{#if d.note}<span class="font-normal"> · {d.note}</span>{/if}
					</h2>
					<table>
						<tbody>
							{#each d.rows as r (r.item.id)}
								<tr class:hinweis={r.item.info}>
									<td class="zeit">{timeLabel(r.item)}</td>
									<td>
										<span class="font-bold">{r.item.title}</span>
										{#if r.note}<span class="notiz">{r.note}</span>{/if}
									</td>
								</tr>
							{/each}
						</tbody>
					</table>
				</section>
			{:else}
				<p>Keine Programmpunkte.</p>
			{/each}
		</article>
	{/each}
</div>

<style>
	@page {
		size: A4;
		margin: 14mm 16mm;
	}
	.druck {
		background: white;
		color: black;
		min-height: 100vh;
	}
	.blatt {
		max-width: 46rem;
		margin: 0 auto;
		padding: 2.5rem 1.5rem;
		break-after: page;
	}
	.blatt:last-child {
		break-after: auto;
	}
	header {
		position: relative;
		padding-right: 5.5rem;
		display: flex;
		flex-direction: column;
		gap: 0.35rem;
		margin-bottom: 1.5rem;
	}
	.agenda {
		position: absolute;
		top: 0;
		right: 0;
		width: 4.5rem;
		height: auto;
	}
	h1 {
		font-size: 1.9rem;
		line-height: 1.15;
		font-weight: 700;
	}
	h2 {
		font-size: 1.05rem;
		font-weight: 700;
		border-bottom: 2px solid black;
		padding-bottom: 0.2rem;
		margin: 1.25rem 0 0.25rem;
		break-after: avoid;
	}
	table {
		width: 100%;
		border-collapse: collapse;
	}
	tr {
		break-inside: avoid;
		border-bottom: 1px solid #c8c8c8;
	}
	td {
		padding: 0.4rem 0;
		vertical-align: top;
	}
	.zeit {
		width: 7.5rem;
		padding-right: 1rem;
		font-variant-numeric: tabular-nums;
		white-space: nowrap;
	}
	.notiz {
		display: block;
		white-space: pre-line;
		font-size: 0.9rem;
	}
	.hinweis {
		font-style: italic;
	}
	@media print {
		.blatt {
			max-width: none;
			padding: 0;
		}
	}
</style>
