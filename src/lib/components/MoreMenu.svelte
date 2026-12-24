<!--
	Was man im Seitenkopf selten braucht (als <li> im Inhalt): schlichte Knöpfe neben dem Hauptknopf, solange
	alles in eine Zeile passt, sonst (Handy, offenes Seitenpanel) hinter „Mehr“.
	Mit `kind` am Ende der Papierkorb dieser Art: was in den letzten 30 Tagen im Jahrgang gelöscht wurde.
-->
<script lang="ts">
	import { toast } from 'svelte-sonner';
	import { ask, change } from '#lib/api/raw.ts';
	import { errorMessage } from '#lib/api/call.ts';
	import type { Snippet } from 'svelte';
	import { leavePanel } from '#lib/utils/panel.ts';
	import MascotNote from './MascotNote.svelte';
	import Menu from './Menu.svelte';
	import SidePanel from './SidePanel.svelte';

	let {
		kind,
		eventId,
		onRestored,
		children
	}: {
		// ohne = kein Papierkorb (kein Recht zum Bearbeiten)
		kind?: 'item' | 'person' | 'location' | 'group';
		eventId: number;
		onRestored?: () => void;
		children?: Snippet;
	} = $props();

	type Entry = {
		id: number;
		kind: string;
		label: string;
		deletedBy: string | null;
		deletedAt: string | Date;
	};
	let entries = $state<Entry[] | null>(null);

	let open = $state(false);
	async function show() {
		if (!(await leavePanel())) return;
		entries = null;
		open = true;
		load();
	}
	async function load() {
		try {
			entries = (await ask<Entry[]>('trash', { eventId })).filter((e) => e.kind === kind);
		} catch (e) {
			entries = [];
			toast.error(errorMessage(e));
		}
	}

	async function restore(entry: Entry) {
		try {
			await change('restoreFromTrash', { id: entry.id, eventId });
			toast.success(`„${entry.label}“ wiederhergestellt.`);
			entries = entries?.filter((e) => e.id !== entry.id) ?? null;
			onRestored?.();
		} catch (e) {
			toast.error(errorMessage(e));
		}
	}

	// Gemessen statt ab fester Breite: wie viel Platz nötig ist, hängt an der Ansicht und den Rechten.
	// Die Knöpfe bleiben dafür auch versteckt im Dokument.
	let fits = $state(false);
	let menu: HTMLElement | undefined;
	let menuWidth = 0;
	function measure(list: HTMLElement) {
		const bar = list.parentElement!;
		const row = bar.parentElement!;
		const title = row.firstElementChild as HTMLElement;
		const observer = new ResizeObserver(() => {
			const others = [...bar.children].filter(
				(el) => !el.matches('.wide, .narrow, .side-panel') && !el.querySelector('.side-panel')
			) as HTMLElement[];
			const gap = (el: HTMLElement) => parseFloat(getComputedStyle(el).columnGap) || 0;
			const rest = others.reduce((sum, el) => sum + el.offsetWidth + gap(bar), 0);
			const beside = row.clientWidth - title.offsetWidth - gap(row);
			if (menu?.offsetWidth) menuWidth = menu.offsetWidth;
			// Stehen die Knöpfe selbst mit „Mehr“ unter dem Titel, haben sie dort die ganze Zeile
			const room = rest + menuWidth > beside ? row.clientWidth : beside;
			fits = rest + list.offsetWidth <= room;
		});
		for (const el of [row, title, bar, list]) observer.observe(el);
		return () => observer.disconnect();
	}

	const when = (at: string | Date) =>
		new Date(at).toLocaleString('de-DE', {
			day: '2-digit',
			month: '2-digit',
			hour: '2-digit',
			minute: '2-digit'
		});
</script>

{#snippet actions()}
	{@render children?.()}
	{#if kind}<li>
			<button onclick={show}>
				<i class="ph-duotone ph-trash" aria-hidden="true"></i> Papierkorb
			</button>
		</li>{/if}
{/snippet}

<ul
	{@attach measure}
	class="wide flex w-max items-center {fits
		? ''
		: 'invisible fixed top-0 left-0'} gap-1 [&_:is(a,button)]:btn [&_:is(a,button)]:btn-ghost [&_:is(a,button)]:btn-sm"
>
	{@render actions()}
</ul>
<div class="narrow" bind:this={menu} hidden={fits}>
	<Menu label="Mehr">
		{#snippet trigger()}
			<i class="ph-bold ph-dots-three" aria-hidden="true"></i><span class="max-sm:hidden">
				Mehr
			</span>
		{/snippet}
		{@render actions()}
	</Menu>
</div>

{#if open}
	<SidePanel title="Papierkorb" onClose={() => (open = false)}>
		<p class="text-base-content/70 text-sm">Gelöschtes bleibt 30 Tage hier.</p>
		{#if !entries}
			<span class="loading loading-spinner loading-sm" aria-label="Lädt"></span>
		{:else if !entries.length}
			<MascotNote who="agenda" quip="So ordentlich ist es sonst nur am Südpol.">
				Nichts gelöscht in den letzten 30 Tagen.
			</MascotNote>
		{:else}
			<ul>
				{#each entries as entry (entry.id)}
					<li class="border-base-300/70 flex items-center gap-3 border-b py-2.5">
						<span class="flex min-w-0 flex-1 flex-col">
							<span class="font-medium break-words">{entry.label}</span>
							<span class="text-base-content/70 text-xs break-words">
								Gelöscht {when(entry.deletedAt)}{entry.deletedBy ? `, ${entry.deletedBy}` : ''}
							</span>
						</span>
						<button class="btn btn-sm btn-outline" onclick={() => restore(entry)}>
							Wiederherstellen
						</button>
					</li>
				{/each}
			</ul>
		{/if}
	</SidePanel>
{/if}
