<!--
	Die Seitenleiste nach dem Vorbild des Mitgliedshubs: Logo des Projekts, Veranstaltungswahl, Navigation,
	unten wer angemeldet ist. `data-theme="dark"` hält sie auch im hellen Modus dunkel – in der CI ist
	`base-100` des dunklen Themes genau das DMUN-Navy, Kontraste und Hover bleiben die von daisyUI.
	Welche Punkte erscheinen, entscheidet die Seite anhand der Berechtigungen (`visibleViews`).
-->
<script lang="ts">
	import { page } from '$app/state';
	import { eventLabel, projectLabel, type Event, type Project, type View } from '#lib/types.ts';
	import EventSwitcher from './EventSwitcher.svelte';
	import { theme } from '#lib/utils/theme.svelte.ts';
	import { VIEW_PAGE } from '#lib/handbuch.ts';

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
		/** ohne = keine Suche anbieten */
		onSearch?: () => void;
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
		onSelectEvent,
		onSearch
	}: Props = $props();

	// Weiße Logos vom DMUN-CDN; die Schutzzone steckt schon in der Datei.
	const LOGO: Record<Project, string> = { dmun: 'dmun', munsh: 'mun-sh', munbw: 'munbw' };

	type Item = { id: View; label: string; icon: string };
	const groups: { title?: string; items: Item[] }[] = [
		{
			items: [
				{ id: 'plan', label: 'Mein Plan', icon: 'ph-user' },
				{ id: 'meine-getraenke', label: 'Meine Getränke', icon: 'ph-beer-bottle' }
			]
		},
		{
			title: 'Planung',
			items: [
				{ id: 'ablauf', label: 'Ablaufplan', icon: 'ph-calendar-dots' },
				{ id: 'lage', label: 'Lagebild', icon: 'ph-van' },
				{ id: 'personen', label: 'Personen', icon: 'ph-users' },
				{ id: 'gruppen', label: 'Gruppen', icon: 'ph-users-three' },
				{ id: 'orte', label: 'Orte', icon: 'ph-map-pin' },
				{ id: 'getraenke', label: 'Getränkeliste', icon: 'ph-receipt' }
			]
		},
		{
			title: 'Versand',
			items: [
				{ id: 'versand', label: 'Slack-Versand', icon: 'ph-paper-plane-tilt' },
				{ id: 'daten', label: 'Veranstaltungen & Daten', icon: 'ph-folders' }
			]
		},
		{
			title: 'Verwaltung',
			items: [
				{ id: 'rollen', label: 'Rollen', icon: 'ph-shield-check' },
				{ id: 'ki-zugang', label: 'KI-Zugang', icon: 'ph-robot' }
			]
		}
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

	const carried = $derived.by(() => {
		const keep = new URLSearchParams(
			[...page.url.searchParams].filter(([k]) => k === 'event' || k === 'tag')
		).toString();
		return keep && `?${keep}`;
	});
</script>

<aside
	data-theme="dark"
	class="bg-base-100 text-base-content flex min-h-full w-72 flex-col gap-4 pt-5 pb-4"
>
	<div class="flex items-center gap-3 px-5">
		<img
			src="https://cdn.dmun.de/cdn/logos/{LOGO[project]}-darkmode.svg"
			alt={projectLabel(project)}
			class="h-14 w-auto"
		/>
		<span class="leading-tight">
			<strong class="block">TMK-Bot</strong><span class="text-sm opacity-75">Masterplan</span>
		</span>
	</div>

	{#if events.length === 1}
		<div class="bg-base-200 mx-5 px-4 py-3 font-bold">{eventLabel(events[0])}</div>
	{:else if events.length > 1}
		<div data-tour="veranstaltung">
			<EventSwitcher {events} selectedId={selectedEventId} onSelect={onSelectEvent} />
		</div>
	{:else if canCreateEvent}
		<p class="mx-6 text-sm opacity-70">
			Noch keine Veranstaltung – unter „Veranstaltungen &amp; Daten“ anlegen.
		</p>
	{/if}

	{#if onSearch}
		<button
			type="button"
			class="btn btn-ghost bg-base-200 mx-5 justify-start gap-3 px-4 font-normal"
			aria-keyshortcuts="Control+K"
			onclick={onSearch}
		>
			<i class="ph-bold ph-magnifying-glass" aria-hidden="true"></i>
			Suchen
			<span class="ml-auto hidden text-sm opacity-75 lg:inline" aria-hidden="true">Strg + K</span>
		</button>
	{/if}

	<nav aria-label="Navigation">
		{#each shownGroups as group (group.title ?? 'main')}
			<ul class="menu w-full px-3 py-0.5">
				{#if group.title}
					<li class="menu-title text-base-content/75">{group.title}</li>
				{/if}
				{#each group.items as item (item.id)}
					{@const active = item.id === view}
					<li>
						<!-- Echte Links: URL ändert sich, Zurück-Button und neuer Tab funktionieren; Veranstaltung und Tag bleiben. -->
						<a
							href="/{item.id}{carried}"
							class="relative {active ? 'menu-active font-bold' : ''}"
							aria-current={active ? 'page' : undefined}
						>
							{#if active}
								<!-- Akzentstreifen als aktive Markierung – die einzige runde Form neben dem Radio. -->
								<span
									aria-hidden="true"
									class="bg-accent absolute top-1/2 -left-3 h-6 w-2 -translate-y-1/2 rounded-full"
								></span>
							{/if}
							<i class="{active ? 'ph-fill' : 'ph-duotone'} {item.icon} text-lg" aria-hidden="true"
							></i>
							{item.label}
						</a>
					</li>
				{/each}
			</ul>
		{/each}
	</nav>

	<div class="flex-1"></div>

	<div class="border-base-content/20 mx-5 flex items-center gap-2 border-t pt-4 text-sm">
		<span
			class="bg-base-200 flex size-9 shrink-0 items-center justify-center rounded-full font-bold"
			aria-hidden="true"
		>
			{initials}
		</span>
		<span class="flex min-w-0 flex-1 flex-col leading-tight">
			<span class="truncate font-bold" title={email}>{email ?? 'Nicht angemeldet'}</span>
			<span class="opacity-75">{roleLabel}</span>
		</span>
		<button
			class="btn btn-ghost btn-sm btn-square"
			onclick={() => theme.toggle()}
			aria-label={theme.resolved === 'dark' ? 'Helles Design' : 'Dunkles Design'}
			title={theme.resolved === 'dark' ? 'Helles Design' : 'Dunkles Design'}
		>
			<i class="ph-duotone {theme.resolved === 'dark' ? 'ph-sun' : 'ph-moon'}" aria-hidden="true"
			></i>
		</button>
		<a
			class="btn btn-ghost btn-sm btn-square"
			href="/hilfe/{VIEW_PAGE[view]}"
			target="_blank"
			rel="noopener"
			aria-label="Handbuch"
			title="Handbuch"
		>
			<i class="ph-duotone ph-book" aria-hidden="true"></i>
		</a>
		<a
			class="btn btn-ghost btn-sm btn-square"
			href="/logout"
			data-sveltekit-reload
			aria-label="Abmelden"
			title="Abmelden"
		>
			<i class="ph-duotone ph-sign-out" aria-hidden="true"></i>
		</a>
	</div>
</aside>
