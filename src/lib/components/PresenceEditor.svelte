<!-- Zeiträume, in denen jemand da ist. Ohne Uhrzeit zählt der ganze Tag, ohne Zeitraum gilt: immer da. -->
<script lang="ts">
	import { rowError, type PresenceRow } from '#lib/presence.ts';

	let { rows = $bindable() }: { rows: PresenceRow[] } = $props();
</script>

<div class="flex flex-col gap-3">
	{#if !rows.length}<p class="text-base-content/70 text-sm">
			Kein Zeitraum eingetragen, gilt als immer anwesend.
		</p>{/if}
	{#each rows as row, i (row)}
		{@const problem = row.fromDate && row.toDate ? rowError(row) : ''}
		<fieldset
			class="bg-base-200 grid grid-cols-[2rem_minmax(0,1fr)_6.5rem_2rem] items-center gap-2 p-3 text-sm"
		>
			<legend class="sr-only">Zeitraum {i + 1}</legend>
			<span>Von</span>
			<input
				class="input input-sm w-full"
				type="date"
				max="9999-12-31"
				aria-label="Von, Datum"
				bind:value={row.fromDate}
				onchange={() => (row.toDate ||= row.fromDate)}
			/>
			<input
				class="input input-sm w-full"
				type="time"
				aria-label="Von, Uhrzeit (optional)"
				bind:value={row.fromTime}
			/>
			<button
				type="button"
				class="btn btn-ghost btn-sm btn-square text-danger"
				onclick={() => rows.splice(i, 1)}
				aria-label="Zeitraum {i + 1} entfernen"
				title="Zeitraum entfernen"
			>
				<i class="fa-solid fa-xmark" aria-hidden="true"></i>
			</button>
			<span>Bis</span>
			<input
				class="input input-sm w-full {problem ? 'input-error' : ''}"
				type="date"
				min={row.fromDate}
				max="9999-12-31"
				aria-label="Bis, Datum"
				bind:value={row.toDate}
			/>
			<input
				class="input input-sm w-full {problem ? 'input-error' : ''}"
				type="time"
				aria-label="Bis, Uhrzeit (optional)"
				bind:value={row.toTime}
			/>
			{#if problem}<p class="text-danger col-span-full">{problem}</p>{/if}
		</fieldset>
	{/each}
	<div class="flex flex-wrap items-center gap-x-3 gap-y-1">
		<button
			type="button"
			class="btn btn-outline btn-sm"
			onclick={() => rows.push({ fromDate: '', fromTime: '', toDate: '', toTime: '' })}
		>
			<i class="fa-solid fa-plus" aria-hidden="true"></i> Zeitraum
		</button>
		{#if rows.length}<span class="text-base-content/70 text-sm">
				Ohne Uhrzeit zählt der ganze Tag.
			</span>{/if}
	</div>
</div>
