<!-- Wer war wie oft dran? Je Person die Aufgaben (Spülen, Kochen …), am seltensten Eingeteilte zuerst oben. -->
<script lang="ts">
	import { choresByPerson, type Chore } from '#lib/chores.ts';
	import { sortRows, type Sort } from '#lib/sort.ts';
	import type { Person } from '#lib/types.ts';
	import MascotNote from './MascotNote.svelte';
	import SortTh from './SortTh.svelte';

	let { people, chores, eventId }: { people: Person[]; chores: Chore[]; eventId: number } =
		$props();

	const by = $derived(choresByPerson(chores));
	const count = (p: Person) => by.get(p.id)?.length ?? 0;
	let sort = $state<Sort>({ by: 'count', desc: false });
	const rows = $derived(sortRows(people, sort.by === 'name' ? (p) => p.name : count, sort.desc));
</script>

{#if !chores.length}
	<MascotNote who="agenda" quip="Und wer spült? Ich kann nicht, ich halte das Klemmbrett.">
		Noch keine Aufgaben. Wähle bei einem Programmpunkt im Ablaufplan die Art „Aufgabe“, zum Beispiel
		für Spülen oder Kochen.
	</MascotNote>
{:else}
	<table class="w-full max-w-4xl text-left text-sm">
		<thead>
			<tr class="text-base-content/70 border-base-300 border-b">
				<SortTh label="Name" by="name" bind:sort class="w-2/5 py-1 pr-4 pl-3 sm:w-1/4" />
				<SortTh label="Anzahl" by="count" bind:sort class="w-24 py-1 pr-6 text-right" />
				<th class="py-1 font-normal">Aufgaben</th>
			</tr>
		</thead>
		<tbody>
			{#each rows as p (p.id)}
				<tr class="border-base-300/70 border-b align-top">
					<td class="py-1.5 pr-4 pl-3 font-medium break-words">{p.name}</td>
					<td class="py-1.5 pr-6 text-right font-bold tabular-nums">{count(p)}</td>
					<td class="py-1.5">
						<ul class="flex flex-wrap gap-x-4">
							{#each by.get(p.id) ?? [] as c (c.id)}
								<li>
									<a
										class="link link-hover"
										href="/ablauf?event={eventId}&tag={c.dayId}&offen={c.id}"
									>
										{c.title}
									</a>
									<span class="text-base-content/70">{c.day}</span>
								</li>
							{:else}
								<li class="text-base-content/70">noch keine</li>
							{/each}
						</ul>
					</td>
				</tr>
			{:else}
				<tr><td colspan="3" class="text-base-content/70 py-6 pl-3">Niemand gefunden.</td></tr>
			{/each}
		</tbody>
	</table>
{/if}
