<!-- Getränkeliste verwalten: Sorten und Preise, Liste schließen, Abrechnung je Person. -->
<script lang="ts">
	import { untrack } from 'svelte';
	import { toast } from 'svelte-sonner';
	import { act } from '#lib/api/call.ts';
	import { liveReload } from '#lib/api/live.ts';
	import { ask, change } from '#lib/api/raw.ts';
	import {
		billOf,
		billText,
		euro,
		parsePrice,
		priceInput,
		priceLabel,
		type Drink,
		type DrinkList
	} from '#lib/drinks.ts';
	import { confirmDialog } from '#lib/utils/dialogs.svelte.ts';
	import { leavePanel } from '#lib/utils/panel.ts';
	import PageHead from './PageHead.svelte';
	import SidePanel from './SidePanel.svelte';

	let { eventId }: { eventId: number | null } = $props();

	let list = $state<DrinkList | null>(null);
	const load = async () => {
		const id = eventId;
		if (!id) return;
		const next = await ask<DrinkList>('drinkList', { eventId: id }).catch(() => list);
		if (id === eventId) list = next;
	};
	$effect(() => {
		void eventId;
		untrack(() => {
			form = null;
			list = null;
			load();
		});
	});

	let live = $state(false);
	$effect(() => untrack(() => liveReload(load, (on) => (live = on))));

	const drinks = $derived(list?.drinks ?? []);
	const people = $derived(list?.people ?? []);
	const totals = $derived(
		Object.fromEntries(
			drinks.map((d) => [d.id, people.reduce((n, p) => n + (p.counts[d.id] ?? 0), 0)])
		)
	);
	const total = $derived(billOf(drinks, totals));

	// ---- Seitenpanel: drink null = neu ----
	type Form = {
		drink: Drink | null;
		name: string;
		free: boolean;
		price: string;
		available: boolean;
	};
	let form = $state<Form | null>(null);
	let clean = $state('');
	const fingerprint = (f: Form | null) =>
		f ? JSON.stringify([f.name, f.free, f.price, f.available]) : '';
	const dirty = $derived(form != null && fingerprint(form) !== clean);
	const badPrice = $derived(form != null && !form.free && parsePrice(form.price) === undefined);
	async function open(drink: Drink | null) {
		if (!(await leavePanel())) return;
		form = {
			drink,
			name: drink?.name ?? '',
			free: drink?.free ?? false,
			price: priceInput(drink?.priceCents ?? null),
			available: drink?.available ?? true
		};
		clean = fingerprint(form);
	}
	async function save() {
		const f = form;
		if (!f || badPrice) return;
		const ok = await act(() =>
			change('saveDrink', {
				eventId,
				id: f.drink?.id,
				name: f.name,
				free: f.free,
				priceCents: f.free ? null : parsePrice(f.price),
				available: f.available
			})
		);
		if (!ok) return;
		form = null;
		await load();
	}
	async function remove(drink: Drink) {
		if (
			!(await confirmDialog({
				title: `„${drink.name}“ löschen?`,
				confirmLabel: 'Löschen',
				danger: true
			}))
		)
			return;
		if (!(await act(() => change('deleteDrink', { id: drink.id })))) return;
		form = null;
		await load();
	}

	async function toggleClosed() {
		const closing = !list?.closedAt;
		const ok = await confirmDialog(
			closing
				? {
						title: 'Getränkeliste schließen?',
						text: 'Danach kann niemand mehr Striche machen oder zurücknehmen. Preise lassen sich weiter ändern.',
						confirmLabel: 'Schließen'
					}
				: {
						title: 'Getränkeliste wieder öffnen?',
						text: 'Alle können dann wieder Striche machen und zurücknehmen. Eine schon verschickte Abrechnung stimmt danach vielleicht nicht mehr.',
						confirmLabel: 'Öffnen'
					}
		);
		if (!ok) return;
		await act(() => change('setDrinksClosed', { eventId, closed: closing }));
		await load();
	}
	async function copy() {
		try {
			await navigator.clipboard.writeText(billText(drinks, people));
			toast.success('Abrechnung kopiert.');
		} catch {
			toast.error('Kopieren hat nicht geklappt. Nimm stattdessen die Excel-Datei.');
		}
	}
</script>

<PageHead
	title="Getränkeliste"
	text="Alle machen ihre Striche selbst unter „Meine Getränke“. Hier pflegst du Sorten und Preise und rechnest ab."
	help="getraenke"
	{live}
>
	{#if eventId && drinks.length}
		<a
			class="btn btn-outline btn-sm"
			href="/druck/getraenke?event={eventId}"
			target="_blank"
			rel="noopener"
		>
			<i class="ph-duotone ph-qr-code" aria-hidden="true"></i> Aushang mit QR-Code
		</a>
	{/if}
	<button class="btn btn-primary btn-sm" onclick={() => open(null)} disabled={!eventId}>
		<i class="ph-bold ph-plus" aria-hidden="true"></i> Sorte
	</button>
</PageHead>

{#if !eventId}
	<p class="text-base-content/70 text-sm">Wähle zuerst links eine Veranstaltung.</p>
{:else if !list}
	<span class="loading loading-spinner loading-sm" aria-label="Lädt"></span>
{:else if !drinks.length}
	<p class="bg-base-200 max-w-prose p-6">
		Noch keine Sorten. Sobald du eine anlegst, steht sie bei allen unter „Meine Getränke“.
	</p>
{:else}
	<section class="flex max-w-3xl flex-col gap-3" data-tour="sorten">
		<h2 class="text-xl font-bold">Sorten</h2>
		<ul class="border-base-300 border-t">
			{#each drinks as d (d.id)}
				<li
					class="border-base-300 hover:bg-base-200 relative flex min-h-11 items-center gap-4 border-b px-3 py-2"
				>
					<button
						type="button"
						class="min-w-0 flex-1 cursor-pointer text-left font-medium break-words after:absolute after:inset-0"
						onclick={() => open(d)}
					>
						{d.name}
					</button>
					{#if !d.available}<span class="text-base-content/70 text-sm">nicht auswählbar</span>{/if}
					<span
						class="text-sm {!d.free && d.priceCents == null
							? 'text-caution'
							: 'text-base-content/75'}"
					>
						{priceLabel(d)}
					</span>
				</li>
			{/each}
		</ul>
	</section>

	<section class="flex flex-col gap-3" data-tour="abrechnung">
		<div class="flex flex-wrap items-center gap-x-4 gap-y-2">
			<h2 class="text-xl font-bold">Abrechnung</h2>
			<span class="text-base-content/75 text-sm">
				{list.closedAt ? 'Liste geschlossen' : 'Liste offen, Striche können sich noch ändern'}
			</span>
			<div class="flex flex-wrap gap-2 sm:ml-auto">
				<button class="btn btn-outline btn-sm" onclick={toggleClosed}>
					{list.closedAt ? 'Wieder öffnen' : 'Liste schließen'}
				</button>
				{#if people.length}
					<button
						class="btn btn-outline btn-sm"
						onclick={copy}
						disabled={!!total.missing.length || !total.cents}
					>
						<i class="ph-duotone ph-copy" aria-hidden="true"></i> Kopieren
					</button>
					<a class="btn btn-outline btn-sm" href="/api/drinks?eventId={eventId}" download>
						<i class="ph-duotone ph-file-xls" aria-hidden="true"></i> Excel
					</a>
				{/if}
			</div>
		</div>
		{#if total.missing.length}
			<p class="bg-warning/15 px-4 py-3 text-sm" role="status">
				<strong>Preis fehlt:</strong>
				{total.missing.map((d) => d.name).join(', ')}. Erst mit allen Preisen steht fest, wer was
				zahlt.
			</p>
		{/if}
		{#if !people.length}
			<p class="text-base-content/75 text-sm">Noch keine Striche.</p>
		{:else}
			<!-- svelte-ignore a11y_no_noninteractive_tabindex (Tabelle scrollt seitlich, auch per Tastatur) -->
			<div class="overflow-x-auto" tabindex="0" role="region" aria-label="Abrechnung je Person">
				<table class="text-sm">
					<thead>
						<tr class="text-base-content/75 border-base-300 border-b align-bottom">
							<th class="bg-base-100 sticky left-0 py-1.5 pr-6 pl-3 text-left font-normal">Name</th>
							{#each drinks as d (d.id)}<th class="max-w-28 px-3 py-1.5 text-right font-normal">
									{d.name}
								</th>{/each}
							<th class="py-1.5 pr-3 pl-6 text-right font-normal">Zu zahlen</th>
						</tr>
					</thead>
					<tbody class="tabular-nums">
						{#each people as p (p.id)}
							{@const bill = billOf(drinks, p.counts)}
							<tr class="border-base-300/70 border-b">
								<th
									class="bg-base-100 sticky left-0 max-w-44 py-1.5 pr-6 pl-3 text-left font-medium break-words"
									scope="row"
								>
									{p.name}
								</th>
								{#each drinks as d (d.id)}<td
										class="px-3 py-1.5 text-right {p.counts[d.id] ? '' : 'text-base-content/60'}"
									>
										{p.counts[d.id] ?? 0}
									</td>{/each}
								<td class="py-1.5 pr-3 pl-6 text-right font-bold whitespace-nowrap">
									{bill.missing.length ? 'Preis fehlt' : euro(bill.cents)}
								</td>
							</tr>
						{/each}
					</tbody>
					<tfoot class="tabular-nums">
						<tr class="font-bold">
							<th class="bg-base-100 sticky left-0 py-1.5 pr-6 pl-3 text-left" scope="row">
								Summe
							</th>
							{#each drinks as d (d.id)}<td class="px-3 py-1.5 text-right">
									{totals[d.id]}
								</td>{/each}
							<td class="py-1.5 pr-3 pl-6 text-right whitespace-nowrap">
								{total.missing.length ? 'Preis fehlt' : euro(total.cents)}
							</td>
						</tr>
					</tfoot>
				</table>
			</div>
		{/if}
	</section>
{/if}

{#if form}
	{@const f = form}
	{#key f.drink?.id}
		<SidePanel title={f.drink?.name ?? 'Neue Sorte'} {dirty} onClose={() => (form = null)}>
			<label class="flex flex-col gap-1">
				<span class="text-sm font-bold">Name</span>
				<input class="input w-full" bind:value={f.name} data-autofocus />
			</label>
			<label class="flex cursor-pointer items-center gap-2 text-sm">
				<input
					type="checkbox"
					class="checkbox checkbox-sm checkbox-primary"
					bind:checked={f.free}
				/>
				Kostenlos
			</label>
			{#if !f.free}
				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">
						Preis in Euro <span class="text-base-content/70 font-normal">(kann nachkommen)</span>
					</span>
					<input
						class="input w-32"
						inputmode="decimal"
						placeholder="1,50"
						aria-invalid={badPrice}
						bind:value={f.price}
					/>
					{#if badPrice}<span class="text-error text-sm" role="alert">
							Bitte einen Betrag wie 1,50 eingeben.
						</span>{/if}
				</label>
			{/if}
			<label class="flex cursor-pointer items-start gap-2 text-sm">
				<input
					type="checkbox"
					class="checkbox checkbox-sm checkbox-primary"
					bind:checked={f.available}
				/>
				<span class="flex flex-col">
					Unter „Meine Getränke“ auswählbar
					<span class="text-base-content/70">
						Ohne Haken bleiben die Striche in der Abrechnung.
					</span>
				</span>
			</label>
			{#snippet footer()}
				{#if f.drink}<button
						class="btn btn-ghost btn-sm text-error mr-auto"
						onclick={() => remove(f.drink!)}
					>
						Löschen
					</button>{/if}
				<button
					class="btn btn-primary ml-auto"
					onclick={save}
					disabled={!f.name.trim() || badPrice}
				>
					Speichern
				</button>
			{/snippet}
		</SidePanel>
	{/key}
{/if}
