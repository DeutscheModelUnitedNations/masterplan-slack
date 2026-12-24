<!-- „Meine Getränke“: ein Tipp = ein Strich. Oben immer die eigene Liste; für andere ein eigener Bereich darunter,
     damit nie eigene Striche neben Knöpfen für jemand anderes stehen. -->
<script lang="ts">
	import { untrack } from 'svelte';
	import { toast } from 'svelte-sonner';
	import { act, errorMessage } from '#lib/api/call.ts';
	import { liveReload } from '#lib/api/live.ts';
	import { ask, change } from '#lib/api/raw.ts';
	import { billOf, euro, priceLabel, type Drink, type MyDrinks } from '#lib/drinks.ts';
	import { eventLabel, type Event } from '#lib/types.ts';
	import { paramId } from '#lib/utils/url.svelte.ts';
	import PageHead from './PageHead.svelte';
	import PersonSelect from './PersonSelect.svelte';
	import TallyMarks from './TallyMarks.svelte';

	let {
		email,
		events = $bindable([]),
		eventId = $bindable(null)
	}: {
		email: string | null;
		/** Eigene Veranstaltungen und die gezeigte, wie in MyPlan (für die Seitenleiste) */
		events?: Event[];
		eventId?: number | null;
	} = $props();

	let name = $state<string | null>(null);
	let data = $state<MyDrinks | null>(null);
	let loaded = $state(false);
	let problem = $state('');
	let forId = $state<number | null>(null);
	let busy = $state(false);
	let live = $state(false);
	const urlEvent = $derived(paramId('event'));
	const shownEvent = $derived(events.find((e) => e.id === eventId));

	// Eine überholte Antwort (Wechsel der Veranstaltung) wird verworfen.
	let request = 0;
	let starting = false;
	async function load() {
		if (!eventId || starting) return;
		const mine = ++request;
		const next = await ask<MyDrinks | null>('myDrinks', { eventId }).catch(() => data);
		if (mine === request) data = next;
	}
	// Welche Veranstaltung die eigene ist, entscheidet der Server wie bei „Mein Plan“.
	async function start(wanted: number | null) {
		const mine = ++request;
		starting = true;
		type Plan = { match: { name: string; eventId: number } | null; events: Event[] };
		let plan: Plan;
		try {
			plan = await ask<Plan>('mySchedule', { eventId: wanted });
		} catch (e) {
			if (mine !== request) return;
			starting = false;
			problem = errorMessage(e);
			return;
		}
		if (mine !== request) return;
		problem = '';
		({ events } = plan);
		eventId = plan.match?.eventId ?? null;
		name = plan.match?.name ?? null;
		forId = null;
		data = null;
		starting = false;
		await load();
		loaded = true;
	}
	$effect(() => {
		const wanted = urlEvent;
		untrack(() => start(wanted));
	});
	// Striche von anderen erscheinen von selbst; gestreut, weil viele die Seite offen haben.
	$effect(() =>
		untrack(() =>
			liveReload(
				// Beim ersten Mal gescheitert (kein Netz): mit der Verbindung noch einmal
				() => (loaded || starting ? load() : start(urlEvent)),
				(on) => (live = on),
				1000
			)
		)
	);

	const open = $derived(!data?.closedAt);
	const counts = $derived(
		(data?.mine ?? []).reduce<Record<number, number>>(
			(all, s) => ({ ...all, [s.drinkId]: (all[s.drinkId] ?? 0) + 1 }),
			{}
		)
	);
	const bill = $derived(billOf(data?.drinks ?? [], counts));
	const fromOthers = $derived(data?.mine.filter((s) => s.by) ?? []);
	const available = $derived(data?.drinks.filter((d) => d.available) ?? []);
	const target = $derived(data?.people.find((p) => p.id === forId));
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
	const add = (d: Drink) => run(() => change('addDrinkStroke', { drinkId: d.id }));
	async function addFor(d: Drink) {
		const other = target;
		if (!other) return;
		if (await run(() => change('addDrinkStroke', { drinkId: d.id, personId: other.id })))
			toast.success(`Strich für ${other.name}: ${d.name}`);
	}
	const undo = (id: number) => run(() => change('removeDrinkStroke', { id }));
</script>

{#snippet strokeList(title: string, rows: { id: number; text: string }[])}
	<section class="flex flex-col gap-1">
		<h2 class="font-bold">{title}</h2>
		<ul class="text-sm">
			{#each rows as r (r.id)}
				<li class="flex min-h-10 flex-wrap items-center gap-x-3">
					{r.text}
					{#if open}<button class="link" onclick={() => undo(r.id)} disabled={busy}>
							Zurücknehmen
						</button>{/if}
				</li>
			{/each}
		</ul>
	</section>
{/snippet}

<PageHead
	help="meine-getraenke"
	title="Meine Getränke"
	{live}
	note={name ? `Für ${name}${shownEvent ? `, ${eventLabel(shownEvent)}` : ''}` : undefined}
/>
{#if problem && !loaded}
	<p class="bg-error/15 px-4 py-3 text-sm" role="alert">{problem}</p>
{:else if !loaded}
	<span class="loading loading-spinner loading-sm" aria-label="Lädt"></span>
{:else if !name}
	<p class="bg-base-200 max-w-prose p-6">
		<strong>{email}</strong> steht in keiner Veranstaltung. Bitte das Orga-Team, genau diese Adresse bei
		dir einzutragen.
	</p>
{:else if !data}
	<p class="bg-base-200 max-w-prose p-6">
		Die Getränkeliste ließ sich nicht laden. Lade die Seite neu.
	</p>
{:else if !data.drinks.length && !data.forOthers.length}
	<p class="bg-base-200 max-w-prose p-6">
		Hier gibt es noch keine Getränke. Sobald das Orga-Team Sorten einträgt, machst du hier deine
		Striche.
	</p>
{:else}
	<div class="flex max-w-3xl flex-col gap-8">
		<div>
			{#if !open}
				<p class="bg-base-200 px-4 py-3">
					Die Liste ist geschlossen, Striche ändern sich nicht mehr.
				</p>
			{/if}
			<ul data-tour="sorten">
				{#each data.drinks as d (d.id)}
					<li
						class="border-base-300 grid grid-cols-[1fr_auto] items-center gap-x-4 gap-y-3 border-b py-4 sm:grid-cols-[11rem_1fr_auto]"
					>
						<span class="flex min-w-0 flex-col">
							<span class="text-xl leading-tight font-bold break-words">{d.name}</span>
							<span class="text-base-content/75 text-sm">{priceLabel(d)}</span>
						</span>
						<span
							class="col-span-2 row-start-2 flex min-h-8 items-center gap-4 sm:col-span-1 sm:row-start-auto"
						>
							<TallyMarks count={counts[d.id] ?? 0} />
							{#if counts[d.id]}
								<span class="text-lg font-bold tabular-nums">
									{counts[d.id]}{' '}<span class="sr-only">Striche</span>
								</span>
							{:else}
								<span class="text-base-content/75 text-sm">Noch kein Strich</span>
							{/if}
						</span>
						{#if open}
							<span class="col-start-2 row-start-1 flex items-center gap-1 sm:col-start-3">
								<button
									class="btn btn-square btn-ghost btn-lg"
									aria-label="Letzten Strich zurücknehmen: {d.name}"
									title="Letzten Strich zurücknehmen"
									disabled={busy || !lastOwn(d)}
									onclick={() => undo(lastOwn(d)!.id)}
								>
									<i class="ph-bold ph-arrow-u-up-left" aria-hidden="true"></i>
								</button>
								{#if d.available}<button
										class="btn btn-primary btn-lg"
										aria-label="Strich machen: {d.name}"
										disabled={busy}
										onclick={() => add(d)}
									>
										<i class="ph-bold ph-plus" aria-hidden="true"></i> Strich
									</button>{/if}
							</span>
						{/if}
					</li>
				{/each}
			</ul>
			<p class="flex items-baseline justify-between gap-4 py-4" data-tour="summe">
				<span class="font-bold">{open ? 'Bisher' : 'Zu zahlen'}</span>
				<span class="flex flex-col items-end">
					<strong class="text-2xl tabular-nums">{euro(bill.cents)}</strong>
					{#if bill.missing.length}<span class="text-base-content/75 text-sm">
							ohne {bill.missing.map((d) => d.name).join(', ')}, Preis folgt
						</span>{/if}
				</span>
			</p>
		</div>
		{#if fromOthers.length}
			{@render strokeList(
				'Von anderen für dich eingetragen',
				fromOthers.map((s) => ({ id: s.id, text: `${drinkName(s.drinkId)}, ${s.by}, ${at(s.at)}` }))
			)}
		{/if}
		{#if open && data.people.length && available.length}
			<section class="flex flex-col gap-3" data-tour="fuer">
				<h2 class="section-title">
					<label for="strich-fuer">Strich für jemand anderes</label>
				</h2>
				<div class="sm:max-w-xs">
					<PersonSelect id="strich-fuer" people={data.people} bind:value={forId} />
				</div>
				{#if target}
					<div class="flex flex-wrap gap-2">
						{#each available as d (d.id)}
							<button
								class="btn btn-outline btn-lg"
								aria-label="Strich machen für {target.name}: {d.name}"
								disabled={busy}
								onclick={() => addFor(d)}
							>
								<i class="ph-bold ph-plus" aria-hidden="true"></i>
								{d.name}
							</button>
						{/each}
					</div>
					<p class="text-base-content/75 text-sm">
						Zählt bei <strong>{target.name}</strong>, nicht bei dir.
					</p>
				{/if}
			</section>
		{/if}
		{#if data.forOthers.length}
			{@render strokeList(
				'Von dir für andere eingetragen',
				data.forOthers.map((s) => ({
					id: s.id,
					text: `${drinkName(s.drinkId)}, ${s.name}, ${at(s.at)}`
				}))
			)}
		{/if}
	</div>
{/if}
