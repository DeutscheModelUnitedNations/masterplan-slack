<!--
	Die Seitenleiste nach dem Vorbild des Mitgliedshubs: Logo des Projekts, Veranstaltungswahl, Navigation,
	unten wer angemeldet ist. `data-theme="dark"` hält sie auch im hellen Modus dunkel – in der CI ist
	`base-100` des dunklen Themes genau das DMUN-Navy, Kontraste und Hover bleiben die von daisyUI.
	Welche Punkte erscheinen, entscheidet die Seite anhand der Berechtigungen (`visibleViews`).
-->
<script lang="ts">
	import { page } from '$app/state';
	import { eventLabel, projectLabel, type Event, type Project, type View } from '$lib/types';
	import EventSwitcher from './EventSwitcher.svelte';
	import { theme } from '$lib/utils/theme.svelte';

	interface Props {
		view: View;
		project: Project;
		visibleViews: View[];
		roleLabel: string;
		canCreateEvent: boolean;
		email: string | null;
		events: Event[];
		selectedEventId: number | null;
		onSelectEvent: (id: number) => void;
	}

	let {
		view,
		project,
		visibleViews,
		roleLabel,
		canCreateEvent,
		email,
		events,
		selectedEventId,
		onSelectEvent
	}: Props = $props();

	// Weiße Logos vom DMUN-CDN; die Schutzzone steckt schon in der Datei.
	const LOGO: Record<Project, string> = { dmun: 'dmun', munsh: 'mun-sh', munbw: 'munbw' };

	type Item = { id: View; label: string; icon: string };
	const groups: { title?: string; items: Item[] }[] = [
		{ items: [{ id: 'plan', label: 'Mein Plan', icon: 'fa-user' }] },
		{
			title: 'Planung',
			items: [
				{ id: 'ablauf', label: 'Ablaufplan', icon: 'fa-calendar-days' },
				{ id: 'lage', label: 'Lagebild', icon: 'fa-van-shuttle' },
				{ id: 'personen', label: 'Personen', icon: 'fa-users' },
				{ id: 'gruppen', label: 'Gruppen', icon: 'fa-people-group' },
				{ id: 'orte', label: 'Orte', icon: 'fa-location-dot' }
			]
		},
		{
			title: 'Versand',
			items: [
				{ id: 'versand', label: 'Slack-Versand', icon: 'fa-paper-plane' },
				{ id: 'daten', label: 'Veranstaltungen & Daten', icon: 'fa-file-spreadsheet' }
			]
		},
		{ title: 'Verwaltung', items: [{ id: 'rollen', label: 'Rollen', icon: 'fa-user-shield' }] }
	];
	const shownGroups = $derived(
		groups
			.map((g) => ({ ...g, items: g.items.filter((i) => visibleViews.includes(i.id)) }))
			.filter((g) => g.items.length > 0)
	);

	const initials = $derived(
		(email ?? '?')
			.split('@')[0]
			.split(/[._-]/)
			.filter(Boolean)
			.slice(0, 2)
			.map((s) => s[0].toUpperCase())
			.join('')
	);
</script>

<aside data-theme="dark" class="bg-base-100 text-base-content flex min-h-full w-72 flex-col gap-4 pt-7 pb-6">
	<div class="flex flex-col gap-1 px-6">
		<img
			src="https://cdn.dmun.de/cdn/logos/{LOGO[project]}-darkmode.svg"
			alt={projectLabel(project)}
			class="h-14 w-auto self-start"
		/>
		<span class="text-xs tracking-widest uppercase opacity-70">TMK-Bot · Masterplan</span>
	</div>

	{#if events.length === 1}
		<div class="bg-base-200 mx-5 px-4 py-3 font-bold">{eventLabel(events[0])}</div>
	{:else if events.length > 1}
		<EventSwitcher {events} selectedId={selectedEventId} onSelect={onSelectEvent} />
	{:else if canCreateEvent}
		<p class="mx-6 text-sm opacity-70">Noch keine Veranstaltung – unter „Veranstaltungen &amp; Daten“ anlegen.</p>
	{/if}

	<nav aria-label="Navigation">
		{#each shownGroups as group (group.title ?? 'main')}
			<ul class="menu w-full px-3 py-1">
				{#if group.title}
					<li class="menu-title">{group.title}</li>
				{/if}
				{#each group.items as item (item.id)}
					{@const active = item.id === view}
					<li>
						<!-- Echte Links: URL ändert sich, Zurück-Button und neuer Tab funktionieren; ?event bleibt. -->
						<a
							href="/{item.id}{page.url.search}"
							class="relative {active ? 'menu-active font-bold' : ''}"
							aria-current={active ? 'page' : undefined}
						>
							{#if active}
								<!-- Akzentstreifen als aktive Markierung – die einzige runde Form neben dem Radio. -->
								<span aria-hidden="true" class="bg-accent absolute top-1/2 -left-3 h-6 w-2 -translate-y-1/2 rounded-full"></span>
							{/if}
							<i class="fa-duotone fa-fw {item.icon}" aria-hidden="true"></i>
							{item.label}
						</a>
					</li>
				{/each}
			</ul>
		{/each}
	</nav>

	<div class="flex-1"></div>

	<div class="border-base-content/20 mx-6 flex flex-col gap-3 border-t pt-5 text-sm">
		<div class="flex items-center gap-3">
			<span class="bg-accent text-accent-content flex size-10 shrink-0 items-center justify-center rounded-full font-bold">
				{initials}
			</span>
			<span class="flex min-w-0 flex-col">
				<span class="truncate font-bold">{email ?? 'Nicht angemeldet'}</span>
				<span class="opacity-70">{roleLabel}</span>
			</span>
		</div>
		<button
			class="btn btn-ghost btn-sm self-start"
			onclick={() => theme.toggle()}
			aria-label="Hell/Dunkel umschalten"
		>
			<i class="fa-solid {theme.resolved === 'dark' ? 'fa-sun' : 'fa-moon'}" aria-hidden="true"></i>
			{theme.resolved === 'dark' ? 'Helles Design' : 'Dunkles Design'}
		</button>
		<a class="btn btn-ghost btn-sm self-start" href="/logout" data-sveltekit-reload>
			<i class="fa-solid fa-right-from-bracket" aria-hidden="true"></i>
			Abmelden
		</a>
	</div>
</aside>
