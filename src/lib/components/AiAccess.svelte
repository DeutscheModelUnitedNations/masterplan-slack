<!--
	KI-Zugang: wie man einen Assistenten (MCP) verbindet, die eigenen Verbindungen und das Protokoll des
	Jahrgangs der gewählten Veranstaltung. Mit ai.log auch die Aufrufe aller, mit E-Mail.
-->
<script lang="ts">
	import { toast } from 'svelte-sonner';
	import { page } from '$app/state';
	import { can, type Access } from '#lib/permissions.ts';
	import { editionLabel, type Event } from '#lib/types.ts';
	import { act } from '#lib/api/call.ts';
	import { ask, change } from '#lib/api/raw.ts';
	import { confirmDialog } from '#lib/utils/dialogs.svelte.ts';
	import PageHead from './PageHead.svelte';

	let { access, event }: { access: Access; event: Event | null } = $props();

	type Connection = {
		id: number;
		client: string;
		createdAt: Date;
		lastUsedAt: Date;
		blocked: boolean;
	};
	type Call = {
		id: number;
		at: Date;
		email?: string;
		client: string;
		tool: string;
		arguments: Record<string, unknown>;
		outcome: 'ok' | 'refused' | 'error';
		message: string | null;
	};

	const canUse = $derived(!!event && can(access, 'ai.use', event.id));
	const canLog = $derived(!!event && can(access, 'ai.log', event.id));
	const serverUrl = $derived(`${page.url.origin}/mcp`);

	let connections = $state<Connection[]>([]);
	let calls = $state<Call[]>([]);
	let everyone = $state(false);
	let loaded = $state(false);

	async function loadConnections() {
		connections = await ask<Connection[]>('aiConnections', {}).catch(() => []);
	}
	async function loadCalls(eventId: number, all: boolean) {
		const rows = await ask<Call[]>('aiCalls', { eventId, all }).catch(() => []);
		if (eventId === event?.id && all === everyone) calls = rows;
		loaded = true;
	}
	$effect(() => {
		loadConnections();
	});
	$effect(() => {
		if (!canLog) everyone = false;
	});
	$effect(() => {
		if (event) loadCalls(event.id, everyone);
	});

	async function revoke(c: Connection) {
		const ok = await confirmDialog({
			title: `${c.client} trennen?`,
			text: 'Der Assistent kann ab sofort nichts mehr lesen oder ändern, bis du ihn hier wieder zulässt.',
			confirmLabel: 'Trennen',
			danger: true
		});
		if (!ok) return;
		await setBlocked(c, true);
	}
	async function setBlocked(c: Connection, blocked: boolean) {
		if (await act(() => change('setAiConnectionBlocked', { id: c.id, blocked })))
			toast.success(`${c.client} ${blocked ? 'getrennt' : 'wieder zugelassen'}.`);
		await loadConnections();
	}

	async function copy() {
		await navigator.clipboard.writeText(serverUrl);
		toast.success('Adresse kopiert.');
	}

	const dateTime = new Intl.DateTimeFormat('de-DE', {
		day: 'numeric',
		month: 'short',
		hour: '2-digit',
		minute: '2-digit'
	});
	const date = new Intl.DateTimeFormat('de-DE', { day: 'numeric', month: 'long', year: 'numeric' });
	const OUTCOME = {
		ok: { label: 'ausgeführt', class: 'text-success' },
		refused: { label: 'abgelehnt', class: 'text-warning' },
		error: { label: 'Fehler', class: 'text-error' }
	} as const;
	const args = (a: Record<string, unknown>) =>
		Object.entries(a)
			.map(([k, v]) => `${k}: ${typeof v === 'string' ? v : JSON.stringify(v)}`)
			.join(', ');
</script>

<PageHead
	help="ki-zugang"
	title="KI-Zugang"
	text="Ein KI-Assistent wie Claude arbeitet mit deinen Berechtigungen im Masterplan. Statt der Namen sieht er erfundene, z. B. „Amsel Mangold“. E-Mail-Adressen sieht er nie."
/>

<div class="flex flex-col gap-10">
	{#if canUse}
		<section class="flex flex-col gap-4" data-tour="verbinden">
			<h2 class="section-title">Assistent verbinden</h2>
			<div class="flex max-w-2xl flex-col gap-1">
				<label for="mcp-url" class="text-sm font-bold">Adresse des Servers</label>
				<div class="join w-full">
					<input
						id="mcp-url"
						class="input join-item w-full font-mono"
						readonly
						value={serverUrl}
						onfocus={(e) => e.currentTarget.select()}
					/>
					<button class="btn btn-primary join-item" onclick={copy}>
						<i class="ph-duotone ph-copy" aria-hidden="true"></i> Kopieren
					</button>
				</div>
			</div>
			<dl class="grid max-w-3xl gap-x-8 gap-y-3 text-sm sm:grid-cols-[10rem_minmax(0,1fr)]">
				<dt class="font-medium">Claude</dt>
				<dd class="text-base-content/80">
					Einstellungen › Konnektoren › Eigenen Konnektor hinzufügen, Adresse einfügen. Beim ersten
					Gebrauch meldest du dich mit deinem GUARD-Konto an.
				</dd>
				<dt class="font-medium">Claude Code</dt>
				<dd class="text-base-content/80">
					<code class="bg-base-200 px-2 py-1 text-xs break-all">
						claude mcp add --transport http tmk-bot {serverUrl}
					</code>, danach in Claude Code <code class="bg-base-200 px-1.5 py-0.5 text-xs">/mcp</code> zum
					Anmelden.
				</dd>
				<dt class="font-medium">Andere</dt>
				<dd class="text-base-content/80">
					Assistenten, die MCP-Server über HTTP mit Anmeldung (OAuth) einbinden. Verlangt einer eine
					Client-ID, bekommst du sie von den Global Admins.
				</dd>
			</dl>
		</section>
	{/if}

	<section class="flex flex-col" data-tour="verbindungen">
		<h2 class="section-title">Deine Verbindungen</h2>
		<ul>
			{#each connections as c (c.id)}
				<li
					class="border-base-300/70 grid min-h-11 items-center gap-x-6 border-b py-1.5 sm:grid-cols-[minmax(0,2fr)_minmax(0,2fr)_minmax(0,2fr)_8rem]"
				>
					<span class="truncate font-medium">{c.client}</span>
					<span class="text-base-content/70 text-sm">
						verbunden am {date.format(new Date(c.createdAt))}
					</span>
					<span class="text-base-content/70 text-sm">
						{c.blocked ? 'getrennt, ' : ''}zuletzt {dateTime.format(new Date(c.lastUsedAt))}
					</span>
					{#if c.blocked}<button
							class="btn btn-ghost btn-xs justify-self-start sm:justify-self-end"
							onclick={() => setBlocked(c, false)}
							aria-label="{c.client} wieder zulassen"
						>
							Wieder zulassen
						</button>{:else}<button
							class="btn btn-ghost btn-xs text-danger justify-self-start sm:justify-self-end"
							onclick={() => revoke(c)}
							aria-label="{c.client} trennen"
						>
							Trennen
						</button>{/if}
				</li>
			{/each}
		</ul>
		{#if !connections.length}
			<p class="text-base-content/70 py-4 text-sm">
				{canUse
					? 'Noch kein Assistent verbunden. Mit der Adresse oben richtest du einen ein.'
					: 'Keine Verbindungen. Für einen Assistenten brauchst du eine Rolle mit „KI-Assistent: nutzen“.'}
			</p>
		{/if}
	</section>

	{#if event && (canUse || canLog)}
		<section class="flex flex-col">
			<div class="border-base-300 flex flex-wrap items-center justify-between gap-4 border-b pb-3">
				<h2 class="text-xl leading-none font-light">
					Protokoll {editionLabel(event)}
				</h2>
				{#if canLog}
					<div class="join" role="group" aria-label="Wessen Aufrufe">
						<button
							class="btn btn-sm join-item {everyone ? 'btn-ghost' : 'btn-active'}"
							aria-pressed={!everyone}
							onclick={() => (everyone = false)}
						>
							Meine
						</button>
						<button
							class="btn btn-sm join-item {everyone ? 'btn-active' : 'btn-ghost'}"
							aria-pressed={everyone}
							onclick={() => (everyone = true)}
						>
							Alle
						</button>
					</div>
				{/if}
			</div>
			<ul>
				{#each calls as call (call.id)}
					{@const outcome = OUTCOME[call.outcome]}
					<li
						class="border-base-300/70 grid gap-x-6 gap-y-0.5 border-b py-2.5 text-sm sm:grid-cols-[8rem_minmax(0,1fr)_7rem]"
					>
						<span class="text-base-content/70 tabular-nums">
							{dateTime.format(new Date(call.at))}
						</span>
						<div class="flex min-w-0 flex-col gap-0.5">
							<span>
								<span class="font-medium">{call.tool}</span>{#if call.email}<span
										class="text-base-content/70"
									>
										· {call.email}
									</span>{/if}<span class="text-base-content/70"> über {call.client}</span>
							</span>
							{#if Object.keys(call.arguments).length}<code
									class="text-base-content/70 truncate text-xs"
									title={args(call.arguments)}
								>
									{args(call.arguments)}
								</code>{/if}
							{#if call.message}<span class="text-base-content/80">{call.message}</span>{/if}
						</div>
						<span class="font-medium sm:text-right {outcome.class}">{outcome.label}</span>
					</li>
				{/each}
			</ul>
			{#if loaded && !calls.length}
				<p class="text-base-content/70 py-4 text-sm">
					{everyone
						? 'In diesem Jahrgang hat noch kein Assistent etwas aufgerufen.'
						: 'Dein Assistent hat in diesem Jahrgang noch nichts aufgerufen.'}
				</p>
			{:else if calls.length >= 300}
				<p class="text-base-content/70 py-4 text-sm">Gezeigt werden die neuesten 300 Aufrufe.</p>
			{/if}
		</section>
	{/if}
</div>
