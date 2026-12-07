<script lang="ts">
	import { client } from '$lib/api/rumbleClient/client';
	import { act } from '$lib/api/call';
	import { SCOPES, type Location } from '$lib/types';
	import { descendantsOf, locationTree } from '$lib/locations';
	import LocationMap from './LocationMap.svelte';

	let {
		locations,
		eventId,
		canEdit,
		reload
	}: { locations: Location[]; eventId: number | null; canEdit: boolean; reload: () => void } = $props();

	let newName = $state('');
	let newLat = $state<number | null>(null);
	let newLng = $state<number | null>(null);
	let newParentId = $state<number | null>(null);
	const tree = $derived(locationTree(locations));
	let saving = $state(false);
	let showPicker = $state(false);

	interface GeocodeResult {
		name: string;
		lat: number;
		lng: number;
	}
	let addressQuery = $state('');
	let searchResults = $state<GeocodeResult[]>([]);
	let searching = $state(false);

	async function searchAddress() {
		if (addressQuery.trim().length < 3) return;
		searching = true;
		try {
			searchResults = [...(await client.query.geocode({ __args: { q: addressQuery.trim() }, name: true, lat: true, lng: true }))];
		} finally {
			searching = false;
		}
	}

	async function setParent(id: number, value: string) {
		const parentId = value ? Number(value) : null;
		if (await act(() => client.mutate.setLocationParent({ __args: { id, parentId } }))) reload();
	}

	async function setScope(id: number, scope: string) {
		if (await act(() => client.mutate.setLocationScope({ __args: { id, scope } }))) reload();
	}

	function pickResult(r: GeocodeResult) {
		newLat = r.lat;
		newLng = r.lng;
		if (!newName.trim()) newName = r.name.split(',')[0];
		searchResults = [];
		addressQuery = '';
		showPicker = true;
	}

	async function addLocation() {
		if (!newName.trim() || !eventId) return;
		saving = true;
		const id = eventId;
		const parentId = newParentId;
		const ok = await act(async () => {
			const created = await client.mutate.createLocation({ __args: { eventId: id, name: newName.trim(), lat: newLat, lng: newLng }, id: true });
			if (parentId != null) await client.mutate.setLocationParent({ __args: { id: created.id, parentId } });
		});
		saving = false;
		if (!ok) return;
		newName = '';
		newLat = null;
		newLng = null;
		newParentId = null;
		showPicker = false;
		reload();
	}

	async function removeLocation(id: number) {
		if (!confirm('Location wirklich löschen? Programmpunkte verlieren dann ihren Ort, Unterorte werden zu eigenständigen Orten.')) return;
		if (await act(() => client.mutate.deleteLocation({ __args: { id } }))) reload();
	}
</script>

<div class="flex flex-col">
	<div class="flex flex-col gap-4">

		<div class="flex flex-col gap-2 max-h-96 overflow-auto">
			{#each tree as { loc, depth } (loc.id)}
				<div class="flex items-center gap-2 text-sm" style:padding-left="{depth * 1.25}rem">
					<span class="flex-1 truncate">
						{#if depth > 0}<i class="fa-solid fa-turn-down-right text-base-content/40 mr-1" aria-hidden="true"></i>{/if}{loc.name}
					</span>
					{#if canEdit}
						{@const excluded = descendantsOf(loc.id, locations)}
						<select
							class="select select-xs w-auto max-w-40"
							title="Liegt in"
							value={loc.parentId ?? ''}
							onchange={(e) => setParent(loc.id, (e.target as HTMLSelectElement).value)}
						>
							<option value="">Oberster Ort</option>
							{#each tree.filter((t) => !excluded.has(t.loc.id)) as t (t.loc.id)}
								<option value={t.loc.id}>in {'\u00a0'.repeat(t.depth * 2)}{t.loc.name}</option>
							{/each}
						</select>
					{/if}
					<span class="text-xs text-base-content/50">
						{loc.lat != null && loc.lng != null ? `${loc.lat.toFixed(4)}, ${loc.lng.toFixed(4)}` : 'keine Koordinaten'}
					</span>
					{#if canEdit}
						<select
							class="select select-xs w-auto"
							title="Reichweite"
							value={loc.scope}
							onchange={(e) => setScope(loc.id, (e.target as HTMLSelectElement).value)}
						>
							{#each SCOPES as s (s.id)}<option value={s.id}>{s.label}</option>{/each}
						</select>
					{:else if loc.scope !== 'event'}
						<span class="badge badge-sm badge-ghost">{SCOPES.find((s) => s.id === loc.scope)?.label}</span>
					{/if}
					{#if canEdit}
						<button
							class="btn btn-ghost btn-xs text-error"
							onclick={() => removeLocation(loc.id)}
							aria-label="Löschen"
						>
							<i class="fa-solid fa-trash"></i>
						</button>
					{/if}
				</div>
			{:else}
				<p class="text-sm text-base-content/60">
					{eventId ? 'Noch keine Locations angelegt.' : 'Erst eine Veranstaltung auswählen.'}
				</p>
			{/each}
		</div>

		{#if canEdit}
		<fieldset class="fieldset">
			<legend class="fieldset-legend">Name</legend>
			<input
				class="input input-bordered input-sm w-full"
				placeholder="z.B. Plenarsaal"
				bind:value={newName}
				disabled={!eventId}
			/>
		</fieldset>

		<fieldset class="fieldset">
			<legend class="fieldset-legend">Liegt in (optional)</legend>
			<select class="select select-bordered select-sm w-full" bind:value={newParentId} disabled={!eventId}>
				<option value={null}>Oberster Ort</option>
				{#each tree as { loc, depth } (loc.id)}
					<option value={loc.id}>{'\u00a0\u00a0'.repeat(depth)}{loc.name}</option>
				{/each}
			</select>
			<p class="text-xs text-base-content/60">Ohne eigene Koordinate wird die des übergeordneten Orts verwendet.</p>
		</fieldset>

		<fieldset class="fieldset">
			<legend class="fieldset-legend">Adresse suchen (OpenStreetMap)</legend>
			<div class="flex gap-2">
				<input
					class="input input-bordered input-sm flex-1"
					placeholder="z.B. Rathausplatz 1, Stuttgart"
					bind:value={addressQuery}
					disabled={!eventId}
					onkeydown={(e) => e.key === 'Enter' && searchAddress()}
				/>
				<button
					class="btn btn-outline btn-sm"
					onclick={searchAddress}
					disabled={!eventId || searching || addressQuery.trim().length < 3}
					aria-label="Adresse suchen"
				>
					{#if searching}
						<span class="loading loading-spinner loading-xs"></span>
					{:else}
						<i class="fa-solid fa-magnifying-glass"></i>
					{/if}
				</button>
			</div>
		</fieldset>

		{#if searchResults.length > 0}
			<div class="flex flex-col gap-1 border border-base-300 p-2 max-h-40 overflow-auto">
				{#each searchResults as r, i (i)}
					<button
						type="button"
						class="text-left text-xs hover:bg-base-200 rounded p-1 truncate"
						onclick={() => pickResult(r)}
					>
						{r.name}
					</button>
				{/each}
			</div>
		{/if}

		<div class="flex items-center justify-between">
			<button
				class="btn btn-ghost btn-xs"
				onclick={() => (showPicker = !showPicker)}
				disabled={!eventId}
			>
				<i class="fa-solid fa-map-location-dot"></i>
				{showPicker ? 'Karte ausblenden' : 'Koordinate stattdessen auf Karte setzen'}
			</button>
			<button
				class="btn btn-primary btn-sm"
				onclick={addLocation}
				disabled={saving || !newName.trim() || !eventId}
				aria-label="Location hinzufügen"
			>
				<i class="fa-solid fa-plus"></i>
			</button>
		</div>

		{#if showPicker}
			<p class="text-xs text-base-content/60">Auf die Karte klicken, um die Koordinate zu setzen.</p>
			<LocationMap lat={newLat} lng={newLng} editable onpick={(lat, lng) => ((newLat = lat), (newLng = lng))} />
			{#if newLat != null && newLng != null}
				<p class="text-xs text-base-content/60">{newLat.toFixed(5)}, {newLng.toFixed(5)}</p>
			{/if}
		{/if}
		{/if}
	</div>
</div>
