<!-- Fahrzeuge der Veranstaltung (Lagebild → Einstellungen): wird sofort gespeichert, wie alles dort. -->
<script lang="ts">
	import { client } from '$lib/api/rumbleClient/client';
	import { act } from '$lib/api/call';
	import { confirmDialog } from '$lib/utils/dialogs.svelte';
	import type { Vehicle } from '$lib/types';

	let { eventId, onChange }: { eventId: number; onChange: () => void } = $props();

	let list = $state<Vehicle[]>([]);
	let draft = $state({ name: '', seats: 8, plate: '' });
	const load = async () => (list = await client.query.vehicles({ __args: { eventId }, id: true, eventId: true, name: true, seats: true, plate: true }));
	$effect(() => {
		eventId;
		load();
	});

	async function run(work: () => Promise<unknown>) {
		if (await act(work)) onChange();
		await load();
	}
	const save = (v: Vehicle) => run(() => client.mutate.updateVehicle({ __args: { id: v.id, name: v.name, seats: Number(v.seats), plate: v.plate || null } }));
	async function add() {
		if (!draft.name.trim()) return;
		await run(() => client.mutate.createVehicle({ __args: { eventId, name: draft.name, seats: Number(draft.seats), plate: draft.plate || null } }));
		draft = { name: '', seats: draft.seats, plate: '' };
	}
	async function remove(v: Vehicle) {
		if (!(await confirmDialog({ title: `„${v.name}“ löschen?`, text: 'Fahrten mit diesem Fahrzeug bleiben, nur ohne Fahrzeug.', confirmLabel: 'Löschen', danger: true }))) return;
		await run(() => client.mutate.deleteVehicle({ __args: { id: v.id } }));
	}
</script>

{#snippet fields(v: { name: string; seats: number; plate: string | null }, onchange?: () => void, label = '')}
	<input class="input input-sm w-full" placeholder="Name, z.B. Bus 1" aria-label="Name{label}" bind:value={v.name} {onchange} />
	<input class="input input-sm w-full" type="number" min="1" max="99" aria-label="Sitzplätze{label}" bind:value={v.seats} {onchange} />
	<input class="input input-sm w-full" placeholder="Kennzeichen" aria-label="Kennzeichen{label}" bind:value={v.plate} {onchange} />
{/snippet}

<fieldset class="border-base-300 flex flex-col gap-3 border-t pt-5">
	<legend class="sr-only">Fahrzeuge</legend>
	<span class="font-bold" aria-hidden="true">Fahrzeuge</span>
	<p class="text-base-content/70 text-sm">Im Programmpunkt einer Fahrt auswählbar. Die Plätze zählen alle Eingeteilten, auch wer fährt.</p>
	<div class="grid grid-cols-[minmax(0,1fr)_4.5rem_minmax(0,0.8fr)_2rem] items-center gap-2">
		<span class="text-base-content/70 text-xs">Name</span><span class="text-base-content/70 text-xs">Plätze</span><span class="text-base-content/70 text-xs">Kennzeichen</span><span></span>
		{#each list as v (v.id)}
			{@render fields(v, () => save(v), ` von ${v.name}`)}
			<button class="btn btn-ghost btn-sm btn-square text-danger" onclick={() => remove(v)} aria-label="{v.name} löschen" title="Löschen"><i class="fa-solid fa-xmark" aria-hidden="true"></i></button>
		{/each}
		{@render fields(draft, undefined, ', neues Fahrzeug')}
		<button class="btn btn-primary btn-sm btn-square" onclick={add} disabled={!draft.name.trim()} aria-label="Fahrzeug hinzufügen" title="Hinzufügen"><i class="fa-solid fa-plus" aria-hidden="true"></i></button>
	</div>
</fieldset>
