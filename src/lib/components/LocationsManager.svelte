<!-- Orte als Baum (Landtag › Plenarsaal); Name, Adresse, Kartenposition und Reichweite im Seitenpanel. -->
<script lang="ts">
	import { client } from '#lib/api/rumbleClient/client.ts';
	import { act } from '#lib/api/call.ts';
	import { SCOPES, type Location, type Scope } from '#lib/types.ts';
	import { indexLocations, locationCoords, locationTree, searchLocations } from '#lib/locations.ts';
	import { confirmDialog } from '#lib/utils/dialogs.svelte.ts';
	import { leavePanel } from '#lib/utils/panel.ts';
	import { navigate, useOpen } from '#lib/utils/url.svelte.ts';
	import MascotNote from './MascotNote.svelte';
	import LocationMap from './LocationMap.svelte';
	import LocationPicker from './LocationPicker.svelte';
	import History from './History.svelte';
	import MoreMenu from './MoreMenu.svelte';
	import PageHead from './PageHead.svelte';
	import SidePanel from './SidePanel.svelte';

	let {
		locations,
		eventId,
		canEdit,
		reload
	}: { locations: Location[]; eventId: number | null; canEdit: boolean; reload: () => void } =
		$props();

	let query = $state('');
	const index = $derived(indexLocations(locations));
	const rows = $derived(
		query.trim()
			? searchLocations(locations, query, index).map((r) => ({
					loc: r.loc,
					depth: 0,
					path: r.path
				}))
			: locationTree(locations).map((t) => ({ ...t, path: t.loc.name }))
	);
	// Geteilte gehören der Veranstaltung, in der sie angelegt wurden; „nur diese“ hieße dort, nicht hier.
	const scopeLabel = (s: Scope, loc?: Location | null) =>
		s === 'event' && loc && loc.eventId !== eventId
			? 'Nur die Veranstaltung, die ihn angelegt hat'
			: (SCOPES.find((x) => x.id === s)?.label ?? s);
	function position(loc: Location): { text: string; missing: boolean } {
		if (loc.lat != null && loc.lng != null)
			return { text: loc.address ?? 'Auf der Karte gesetzt', missing: false };
		return locationCoords(loc.id, index)
			? { text: 'Wie übergeordneter Ort', missing: false }
			: { text: 'Keine Kartenposition', missing: true };
	}

	// ---- Seitenpanel: loc null = neu ----------------------------------------------
	type Form = {
		loc: Location | null;
		name: string;
		parentId: number | null;
		scope: Scope;
		address: string;
		lat: number | null;
		lng: number | null;
	};
	let form = $state<Form | null>(null);
	let clean = '';
	let saving = $state(false);
	const snapshot = (f: Form) => JSON.stringify({ ...f, loc: null });
	const dirty = $derived(form != null && !saving && snapshot(form) !== clean);

	async function open(loc: Location | null) {
		if (!(await leavePanel())) return;
		form = {
			loc,
			name: loc?.name ?? '',
			parentId: loc?.parentId ?? null,
			scope: loc?.scope ?? 'event',
			address: loc?.address ?? '',
			lat: loc?.lat ?? null,
			lng: loc?.lng ?? null
		};
		clean = snapshot(form);
		navigate({ offen: loc?.id ?? null });
		results = null;
		addressQuery = '';
		moving = false;
	}

	function close() {
		form = null;
		navigate({ offen: null });
	}
	useOpen(
		() => locations,
		() => form?.loc?.id,
		open
	);

	// ---- Adresssuche ----------------------------------------------------------------
	let addressQuery = $state('');
	// Ein gesetzter Pin ist gesperrt, bis „Pin versetzen“ ihn für einen Klick freigibt
	let moving = $state(false);
	let results = $state<{ name: string; lat: number; lng: number }[] | null>(null);
	let searching = $state(false);
	async function searchAddress() {
		if (addressQuery.trim().length < 3 || searching) return;
		searching = true;
		await act(async () => {
			results = [
				...(await client.query.geocode({
					__args: { q: addressQuery.trim() },
					name: true,
					lat: true,
					lng: true
				}))
			];
		});
		searching = false;
	}
	function pickResult(r: { name: string; lat: number; lng: number }) {
		if (!form) return;
		moving = false;
		form.lat = r.lat;
		form.lng = r.lng;
		form.address = r.name;
		if (!form.name.trim()) form.name = r.name.split(',')[0];
		results = null;
		addressQuery = '';
	}

	async function save() {
		if (!form?.name.trim() || !eventId || saving) return;
		const mine = form;
		const { loc, parentId, scope, lat, lng } = form;
		const input = { name: form.name.trim(), lat, lng, address: form.address.trim() || null };
		const event = eventId;
		saving = true;
		let id = loc?.id ?? 0;
		const ok = await act(async () => {
			id ||= (
				await client.mutate.createLocation({ __args: { eventId: event, ...input }, id: true })
			).id;
			// Nur Geändertes: was andere inzwischen gespeichert haben, bleibt.
			const changed = Object.fromEntries(
				Object.entries(input).filter(([k, v]) => v !== (loc?.[k as keyof typeof input] ?? null))
			);
			if (loc && Object.keys(changed).length)
				await client.mutate.updateLocation({ __args: { id, ...changed } });
			const before = { parentId: loc?.parentId ?? null, scope: loc?.scope ?? 'event' };
			// Ein Unterort darf nie weiter sichtbar sein als der Ort darüber: enger werden vor dem Umhängen, weiter danach.
			const rank = (s: Scope) => SCOPES.findIndex((x) => x.id === s);
			const setScope = () => client.mutate.setLocationScope({ __args: { id, scope } });
			if (rank(scope) < rank(before.scope)) await setScope();
			if (parentId !== before.parentId)
				await client.mutate.setLocationParent({ __args: { id, parentId } });
			if (rank(scope) > rank(before.scope)) await setScope();
		});
		// Beim Anlegen kann der Ort trotz Fehler schon da sein; offen lassen hieße doppelt anlegen.
		if ((ok || (!loc && id)) && form === mine) close();
		saving = false;
		reload();
	}

	async function remove(loc: Location) {
		if (
			!(await confirmDialog({
				title: `„${loc.name}“ löschen?`,
				text: 'Programmpunkte verlieren dann ihren Ort, Fahrten von hier werden zu normalen Terminen. Hier festgelegte Startorte fallen weg, Unterorte werden eigenständig. 30 Tage lang lässt sich der Ort aus dem Papierkorb zurückholen.',
				confirmLabel: 'Löschen',
				danger: true
			}))
		)
			return;
		if (!(await act(() => client.mutate.deleteLocation({ __args: { id: loc.id } })))) return;
		close();
		reload();
	}
</script>

<PageHead
	help="orte"
	title="Orte"
	text="Räume und Treffpunkte. Mit Kartenposition gibt es Karte, Route und Fahrtzeit."
>
	{#if eventId}<MoreMenu kind={canEdit ? 'location' : undefined} {eventId} onRestored={reload}>
			<li>
				<a href="/druck?event={eventId}&art=ort" target="_blank" rel="noopener">
					<i class="ph-duotone ph-printer" aria-hidden="true"></i> Raumpläne drucken
				</a>
			</li>
		</MoreMenu>{/if}
	{#if canEdit}
		<button class="btn btn-primary btn-sm" onclick={() => open(null)} disabled={!eventId}>
			<i class="ph-bold ph-plus" aria-hidden="true"></i> Ort
		</button>
	{/if}
</PageHead>

{#if !eventId}
	<p class="text-base-content/70 text-sm">Wähle zuerst links eine Veranstaltung.</p>
{:else if !locations.length}
	<MascotNote who="ping" quip="Irgendwo muss ich doch landen können!">
		Noch keine Orte. {canEdit
			? 'Lege z. B. zuerst das Tagungsgebäude an und danach seine Räume als Unterorte.'
			: ''}
	</MascotNote>
{:else}
	<div class="flex flex-col gap-4">
		<label class="input input-sm w-72 max-w-full">
			<i class="ph-bold ph-magnifying-glass opacity-50" aria-hidden="true"></i>
			<input type="search" placeholder="Ort suchen" aria-label="Ort suchen" bind:value={query} />
		</label>
		<div class="@container">
			<ul class="border-base-300/70 gap-x-8 border-t @4xl:columns-2">
				{#each rows as { loc, depth, path } (loc.id)}
					{@const on = form?.loc?.id === loc.id}
					{@const pos = position(loc)}
					<li class="border-base-300/70 break-inside-avoid border-b">
						<button
							type="button"
							class="hover:bg-base-200 relative grid w-full cursor-pointer grid-cols-2 items-baseline gap-x-3 py-1 text-sm leading-5 pointer-coarse:py-2.5 pr-2 pl-3 text-left sm:grid-cols-[minmax(0,1fr)_minmax(0,1fr)_auto] {on
								? 'bg-base-200'
								: ''}"
							onclick={() => open(loc)}
						>
							{#if on}<span
									aria-hidden="true"
									class="bg-accent absolute inset-y-1 left-0.5 w-1.5 rounded-full"
								></span>{/if}
							<span
								class="truncate {depth ? '' : 'font-medium'}"
								style:padding-left="{depth * 1.25}rem"
							>
								{#if depth}<span
										class="border-base-content/40 mr-2 mb-1 inline-block h-2.5 w-2 border-b border-l"
										aria-hidden="true"
									></span>{/if}{path}
							</span>
							<span class="truncate {pos.missing ? 'text-caution' : 'text-base-content/70'}">
								{pos.text}
							</span>
							{#if loc.scope !== 'event'}<span class="badge badge-ghost badge-sm h-auto py-0.5">
									{scopeLabel(loc.scope)}
								</span>{/if}
						</button>
					</li>
				{:else}
					<li class="text-base-content/70 border-base-300/70 border-b py-6 text-sm">
						Kein Ort gefunden.
					</li>
				{/each}
			</ul>
		</div>
	</div>
{/if}

{#if form}
	{#key form.loc?.id}
		<SidePanel title={form.loc?.name ?? 'Neuer Ort'} {dirty} onClose={close}>
			<fieldset class="contents" disabled={!canEdit}>
				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">Name</span>
					<input
						class="input w-full"
						placeholder="z. B. Plenarsaal"
						bind:value={form.name}
						data-autofocus={form.loc ? undefined : true}
					/>
				</label>
				<div class="flex flex-col gap-1">
					<span class="text-sm font-bold">Liegt in</span>
					<LocationPicker
						{locations}
						bind:value={form.parentId}
						noneLabel="Eigenständiger Ort"
						excludeSubtreeOf={form.loc?.id ?? null}
						label="Liegt in"
					/>
				</div>

				<div class="flex flex-col gap-2">
					<span class="text-sm font-bold">Kartenposition</span>
					{#if canEdit}
						<div class="flex gap-2">
							<input
								class="input w-full flex-1"
								type="search"
								placeholder="Adresse suchen, z. B. Rathausplatz 1, Stuttgart"
								aria-label="Adresse suchen"
								bind:value={addressQuery}
								onkeydown={(e) => e.key === 'Enter' && searchAddress()}
							/>
							<button
								class="btn btn-outline"
								onclick={searchAddress}
								disabled={searching || addressQuery.trim().length < 3}
							>
								{#if searching}<span class="loading loading-spinner loading-xs"></span>{/if}Suchen
							</button>
						</div>
					{/if}
					{#if results}
						<ul class="border-base-300 max-h-52 overflow-auto border text-sm">
							{#each results as r, i (i)}
								<li>
									<button
										type="button"
										class="hover:bg-base-200 w-full cursor-pointer px-3 py-2 text-left"
										onclick={() => pickResult(r)}
									>
										{r.name}
									</button>
								</li>
							{:else}
								<li class="text-base-content/70 px-3 py-2">
									Keine Adresse gefunden. Setz die Position stattdessen per Klick auf die Karte.
								</li>
							{/each}
						</ul>
					{/if}
					<LocationMap
						lat={form.lat}
						lng={form.lng}
						height="240px"
						editable={canEdit && (moving || form.lat == null)}
						onpick={(lat, lng) => {
							if (!form) return;
							form.lat = lat;
							form.lng = lng;
							moving = false;
						}}
					/>
					{#if form.lat != null}
						{#if canEdit}
							<div class="flex flex-wrap items-center gap-2">
								<button
									type="button"
									class="btn btn-outline btn-sm"
									aria-pressed={moving}
									onclick={() => (moving = !moving)}
								>
									{moving ? 'Doch nicht versetzen' : 'Pin versetzen'}
								</button>
								<button
									type="button"
									class="btn btn-ghost btn-sm"
									onclick={() => {
										if (!form) return;
										form.lat = null;
										form.lng = null;
										moving = false;
									}}
								>
									Position entfernen
								</button>
								<span class="text-base-content/70 text-sm" role="status">
									{moving ? 'Klick auf die neue Stelle.' : ''}
								</span>
							</div>
						{/if}
					{:else}
						<p class="text-base-content/70 text-sm">
							{#if form.parentId != null}
								Ohne eigene Position gilt die des übergeordneten Orts.
							{/if}
							{#if canEdit}Adresse suchen oder auf die Karte klicken.{/if}
						</p>
					{/if}
				</div>

				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">
						Adresse für die Navigation <span class="text-base-content/70 font-normal">
							(optional)
						</span>
					</span>
					<input
						class="input w-full"
						placeholder="Wird aus der Suche übernommen"
						bind:value={form.address}
					/>
				</label>
				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">Sichtbar in</span>
					<select class="select w-full" bind:value={form.scope}>
						{#each SCOPES as s (s.id)}<option value={s.id}>
								{scopeLabel(s.id, form.loc)}
							</option>{/each}
					</select>
				</label>
			</fieldset>
			{#if form.loc && eventId}<a
					class="btn btn-ghost btn-sm self-start"
					href="/druck?event={eventId}&art=ort&id={form.loc.id}"
					target="_blank"
					rel="noopener"
				>
					<i class="ph-duotone ph-printer" aria-hidden="true"></i> Raumplan drucken
				</a>{/if}
			{#if form.loc}<History kind="location" id={form.loc.id} />{/if}
			{#snippet footer()}
				{#if canEdit}
					{#if form?.loc}<button
							class="btn btn-ghost btn-sm text-danger"
							onclick={() => remove(form!.loc!)}
						>
							Löschen
						</button>{/if}
					<button
						class="btn btn-primary ml-auto"
						onclick={save}
						disabled={saving || !form?.name.trim()}
					>
						{form?.loc ? 'Speichern' : 'Anlegen'}
					</button>
				{/if}
			{/snippet}
		</SidePanel>
	{/key}
{/if}
