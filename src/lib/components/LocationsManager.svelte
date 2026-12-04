<script lang="ts">
	import { client } from '$lib/api/rumbleClient/client';
	import { act } from '$lib/api/call';
	import { SCOPES, type Location } from '$lib/types';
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
		const ok = await act(() => client.mutate.createLocation({ __args: { eventId: id, name: newName.trim(), lat: newLat, lng: newLng }, id: true }));
		saving = false;
		if (!ok) return;
		newName = '';
		newLat = null;
		newLng = null;
		showPicker = false;
		reload();
	}

	async function removeLocation(id: number) {
		if (!confirm('Location wirklich löschen? Programmpunkte verlieren dann ihren Ort.')) return;
		if (await act(() => client.mutate.deleteLocation({ __args: { id } }))) reload();
	}
</script>

<div class="flex flex-col">
	<div class="flex flex-col gap-4">

		<div class="flex flex-col gap-2 max-h-56 overflow-auto">
			{#each locations as loc (loc.id)}
				<div class="flex items-center gap-2 text-sm">
					<span class="flex-1 truncate">{loc.name}</span>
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
