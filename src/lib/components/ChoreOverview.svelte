<!-- Wer war wie oft dran? Je Person die Aufgaben (Spülen, Kochen …), am seltensten Eingeteilte oben. -->
<script lang="ts">
	import { choresByPerson, type Chore } from '#lib/chores.ts';
	import type { Person } from '#lib/types.ts';

	let { people, chores, eventId }: { people: Person[]; chores: Chore[]; eventId: number } =
		$props();

	const by = $derived(choresByPerson(chores));
	const count = (p: Person) => by.get(p.id)?.length ?? 0;
	const rows = $derived(people.toSorted((a, b) => count(a) - count(b)));
</script>

{#if !chores.length}
	<p class="bg-base-200 max-w-prose p-6">
		Noch keine Aufgaben. Wähle bei einem Programmpunkt im Ablaufplan die Art „Aufgabe“, zum Beispiel
		für Spülen oder Kochen.
	</p>
{:else}
	<table class="w-full max-w-4xl text-left text-sm">
		<thead>
			<tr class="text-base-content/70 border-base-300 border-b">
				<th class="w-2/5 py-1 pr-4 pl-3 font-normal sm:w-1/4">Name</th>
				<th class="w-16 py-1 pr-6 text-right font-normal">Anzahl</th>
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
