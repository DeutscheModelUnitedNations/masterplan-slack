<!-- „Mein Plan“: den eigenen Plan als Kalender abonnieren (geheimer Link, siehe services/calendar.ts). -->
<script lang="ts">
	import { change } from '#lib/api/raw.ts';
	import { toast } from 'svelte-sonner';
	import { client } from '#lib/api/rumbleClient/client.ts';
	import { act } from '#lib/api/call.ts';
	import { confirmDialog } from '#lib/utils/dialogs.svelte.ts';
	import { leavePanel } from '#lib/utils/panel.ts';
	import SidePanel from './SidePanel.svelte';

	let {
		eventId,
		status,
		onChange
	}: {
		eventId: number;
		status: { since: string | Date; until: string | null } | null;
		onChange: () => void;
	} = $props();

	let open = $state(false);
	// Nur direkt nach dem Erzeugen bekannt; gespeichert ist nur der Hash.
	let url = $state<string | null>(null);
	const day = (d: string | Date) =>
		new Date(d).toLocaleDateString('de-DE', { day: 'numeric', month: 'long', year: 'numeric' });

	async function create() {
		if (
			status &&
			!(await confirmDialog({
				title: 'Neuen Link erzeugen?',
				text: 'Der bisherige Link funktioniert dann nicht mehr. Kalender, die ihn abonniert haben, bleiben leer stehen.',
				confirmLabel: 'Neuen Link erzeugen',
				danger: true
			}))
		)
			return;
		let path = '';
		if (!(await act(async () => (path = await change<string>('createCalendarLink', { eventId })))))
			return;
		url = new URL(path, location.origin).href;
		onChange();
	}
	async function remove() {
		if (
			!(await confirmDialog({
				title: 'Kalender-Abo beenden?',
				text: 'Der Link funktioniert dann nicht mehr.',
				confirmLabel: 'Beenden',
				danger: true
			}))
		)
			return;
		if (!(await act(() => client.mutate.deleteCalendarLink({ __args: { eventId } })))) return;
		url = null;
		onChange();
	}
	async function copy() {
		await navigator.clipboard.writeText(url!);
		toast.success('Link kopiert');
	}
</script>

<p class="flex flex-wrap items-center gap-x-3 gap-y-1 text-sm">
	<span>
		<strong>Kalender-Abo:</strong>
		{status
			? `eingerichtet${status.until ? `, gilt bis ${day(status.until)}` : ''}`
			: 'nicht eingerichtet'}
	</span>
	<button
		class="btn btn-outline btn-xs"
		onclick={async () => (await leavePanel()) && (open = true)}
	>
		{status ? 'Verwalten' : 'Einrichten'}
	</button>
</p>

{#if open}
	<SidePanel title="Kalender-Abo" onClose={() => ((open = false), (url = null))}>
		<p class="text-sm">
			Dein Plan erscheint in Google Kalender, Apple Kalender oder Outlook und aktualisiert sich von
			selbst. Wie oft, entscheidet die Kalender-App, bei Google kann es einige Stunden dauern.
		</p>
		<p class="bg-warning/15 px-3 py-2 text-sm" role="note">
			Wer den Link hat, sieht deinen Plan: Titel, Zeit und Ort, keine Namen anderer. Gib ihn nicht
			weiter. Falls doch, erzeuge einen neuen.
		</p>

		{#if url}
			<div class="flex flex-col gap-2">
				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">Dein Link</span>
					<input
						class="input input-sm w-full"
						readonly
						value={url}
						onfocus={(e) => e.currentTarget.select()}
					/>
				</label>
				<div class="flex flex-wrap gap-2">
					<button class="btn btn-outline btn-sm" onclick={copy}>
						<i class="ph-duotone ph-copy" aria-hidden="true"></i> Link kopieren
					</button>
					<a class="btn btn-outline btn-sm" href={url.replace(/^https?:/, 'webcal:')}>
						In Kalender-App öffnen
					</a>
				</div>
				<p class="text-base-content/70 text-sm">
					Google Kalender: links bei „Weitere Kalender“ auf + und „Per URL“, dann den Link einfügen.
					Der Link wird nur jetzt angezeigt.
				</p>
			</div>
		{:else if status}
			<p class="text-sm">
				Eingerichtet am {day(status.since)}{status.until ? `, gilt bis ${day(status.until)}` : ''}.
				Den Link selbst zeigen wir aus Sicherheitsgründen nicht noch einmal.
			</p>
		{/if}
		{#if status}
			<div class="flex flex-wrap gap-2">
				<button class="btn btn-outline btn-sm" onclick={create}>Neuen Link erzeugen</button>
				<button class="btn btn-ghost btn-sm text-danger" onclick={remove}>Abo beenden</button>
			</div>
		{:else}
			<button class="btn btn-outline btn-sm self-start" onclick={create}>Link erzeugen</button>
		{/if}
		<p class="text-base-content/70 text-sm">
			Der Link gilt bis 30 Tage nach dem letzten Tag und endet, wenn sich deine E-Mail-Adresse
			ändert.
		</p>
	</SidePanel>
{/if}
