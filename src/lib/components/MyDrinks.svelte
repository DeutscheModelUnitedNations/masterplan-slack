<!-- Getränkeliste in „Mein Plan“: ein Tipp = ein Strich, für sich oder für jemand anderes. -->
<script lang="ts">
	import { untrack } from 'svelte';
	import { toast } from 'svelte-sonner';
	import { act } from '#lib/api/call.ts';
	import { ask, change } from '#lib/api/raw.ts';
	import { billOf, euro, priceLabel, type Drink, type MyDrinks } from '#lib/drinks.ts';
	import { param } from '#lib/utils/url.svelte.ts';

	let { eventId }: { eventId: number } = $props();

	let data = $state<MyDrinks | null>(null);
	let forId = $state<number | null>(null);
	let busy = $state(false);
	let section = $state<HTMLElement>();

	const load = async () => {
		data = await ask<MyDrinks | null>('myDrinks', { eventId }).catch(() => data);
	};
	$effect(() => {
		void eventId;
		untrack(() => load());
	});
	// Vom QR-Code am Kühlschrank: direkt zur Liste
	let jumped = false;
	$effect(() => {
		if (!section || jumped || !param('getraenke')) return;
		jumped = true;
		section.scrollIntoView();
	});

	const open = $derived(!data?.closedAt);
	const counts = $derived(
		(data?.mine ?? []).reduce<Record<number, number>>(
			(all, s) => ({ ...all, [s.drinkId]: (all[s.drinkId] ?? 0) + 1 }),
			{}
		)
	);
	const bill = $derived(billOf(data?.drinks ?? [], counts));
	const fromOthers = $derived(data?.mine.filter((s) => s.by) ?? []);
	const shown = $derived(
		data != null && (data.drinks.length > 0 || data.forOthers.length > 0) ? data : null
	);
	const drinkName = (id: number) => data?.drinks.find((d) => d.id === id)?.name ?? 'Getränk';
	const at = (v: string | Date) =>
		new Date(v).toLocaleString('de-DE', { weekday: 'short', hour: '2-digit', minute: '2-digit' });
	// Der letzte selbst gemachte Strich; die von anderen stehen einzeln darunter
	const lastOwn = (d: Drink) => data?.mine.findLast((s) => s.drinkId === d.id && !s.by);

	async function run(work: () => Promise<unknown>) {
		if (busy) return false;
		busy = true;
		const ok = await act(work);
		await load();
		busy = false;
		return ok;
	}
	async function add(d: Drink) {
		const other = data?.people.find((p) => p.id === forId);
		if (!(await run(() => change('addDrinkStroke', { drinkId: d.id, personId: other?.id }))))
			return;
		// Danach wieder für sich selbst, damit der nächste Strich nicht aus Versehen bei anderen landet
		forId = null;
		if (other) toast.success(`Strich für ${other.name}: ${d.name}`);
	}
	const undo = (id: number) => run(() => change('removeDrinkStroke', { id }));
</script>

{#snippet strokeList(title: string, rows: { id: number; text: string }[])}
	<div class="flex flex-col gap-1 text-sm">
		<h3 class="font-bold">{title}</h3>
		<ul>
			{#each rows as r (r.id)}
				<li class="flex min-h-9 flex-wrap items-center gap-x-3">
					{r.text}
					{#if open}<button class="link" onclick={() => undo(r.id)} disabled={busy}>
							Zurücknehmen
						</button>{/if}
				</li>
			{/each}
		</ul>
	</div>
{/snippet}

{#if shown}
	<section
		bind:this={section}
		class="flex max-w-2xl scroll-mt-4 flex-col gap-4"
		aria-labelledby="getraenke-titel"
	>
		<div class="flex flex-wrap items-baseline justify-between gap-x-4 gap-y-1">
			<h2 id="getraenke-titel" class="text-xl font-bold">Getränkeliste</h2>
			{#if bill.missing.length}
				<span class="text-base-content/75 text-sm">Preise folgen</span>
			{:else if bill.cents}
				<span class="text-sm">
					{open ? 'Bisher' : 'Zu zahlen'}: <strong class="tabular-nums">{euro(bill.cents)}</strong>
				</span>
			{/if}
		</div>
		{#if open}
			<label class="flex flex-wrap items-center gap-2 text-sm">
				Strich für
				<select class="select select-sm w-auto" bind:value={forId}>
					<option value={null}>mich</option>
					{#each shown.people as p (p.id)}<option value={p.id}>{p.name}</option>{/each}
				</select>
			</label>
		{:else}
			<p class="text-base-content/75 text-sm">
				Die Liste ist geschlossen, Striche ändern sich nicht mehr.
			</p>
		{/if}
		<ul class="border-base-300 border-t">
			{#each shown.drinks as d (d.id)}
				<li class="border-base-300 flex items-center gap-3 border-b py-2">
					<span class="flex min-w-0 flex-1 flex-col">
						<span class="font-medium break-words">{d.name}</span>
						<span class="text-base-content/75 text-sm">{priceLabel(d)}</span>
					</span>
					<span class="text-xl font-bold tabular-nums">
						{counts[d.id] ?? 0}{' '}<span class="sr-only">Striche</span>
					</span>
					{#if open}
						<button
							class="btn btn-square btn-ghost"
							aria-label="Letzten Strich zurücknehmen: {d.name}"
							title="Letzten Strich zurücknehmen"
							disabled={busy || !lastOwn(d)}
							onclick={() => undo(lastOwn(d)!.id)}
						>
							<i class="ph-bold ph-arrow-u-up-left" aria-hidden="true"></i>
						</button>
						{#if d.available}<button
								class="btn btn-primary"
								aria-label="Strich machen: {d.name}"
								disabled={busy}
								onclick={() => add(d)}
							>
								<i class="ph-bold ph-plus" aria-hidden="true"></i> Strich
							</button>{/if}
					{/if}
				</li>
			{/each}
		</ul>
		{#if fromOthers.length}
			{@render strokeList(
				'Von anderen für dich eingetragen',
				fromOthers.map((s) => ({ id: s.id, text: `${drinkName(s.drinkId)}, ${s.by}, ${at(s.at)}` }))
			)}
		{/if}
		{#if shown.forOthers.length}
			{@render strokeList(
				'Von dir für andere eingetragen',
				shown.forOthers.map((s) => ({
					id: s.id,
					text: `${drinkName(s.drinkId)}, ${s.name}, ${at(s.at)}`
				}))
			)}
		{/if}
	</section>
{/if}
