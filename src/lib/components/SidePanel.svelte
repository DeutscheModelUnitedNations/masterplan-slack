<!--
	Seitenpanel rechts für alles, was man aus einer Liste heraus öffnet. Nicht modal: die Liste daneben
	bleibt bedienbar (siehe .side-panel in app.css). Esc schließt, der Fokus geht danach zurück.
	Ungespeicherte Änderungen (`dirty`) werden vor dem Schließen und vor einem Seitenwechsel abgefragt.
-->
<script lang="ts">
	import { onMount, untrack, type Snippet } from 'svelte';
	import { beforeNavigate, goto } from '$app/navigation';
	import {
		closePanel,
		leavePanel,
		mayLeavePanel,
		panelDirty,
		registerPanel
	} from '#lib/utils/panel.ts';
	import { isOwnNavigation, whileLeaving } from '#lib/utils/url.svelte.ts';

	let {
		title,
		subtitle = '',
		dirty = false,
		onClose,
		children,
		footer
	}: {
		title: string;
		subtitle?: string;
		dirty?: boolean;
		onClose: () => void;
		children: Snippet;
		footer?: Snippet;
	} = $props();

	const titleId = $props.id();
	let panel: HTMLElement;

	onMount(() => {
		const opener = document.activeElement as HTMLElement | null;
		const unregister = registerPanel({ dirty: () => dirty, close: () => untrack(() => onClose()) });
		(panel.querySelector<HTMLElement>('[data-autofocus]') ?? panel).focus({ preventScroll: true });
		return () => {
			unregister();
			// Nur zurückgeben, wenn der Fokus im Panel lag - nicht, wenn gerade etwas anderes angeklickt wurde.
			if (
				(panel.contains(document.activeElement) || document.activeElement === document.body) &&
				opener?.isConnected
			) {
				opener.focus({ preventScroll: true });
				// Neben dem Panel war der Knopf vielleicht ausgeblendet (MoreMenu misst erst im nächsten Bild neu)
				requestAnimationFrame(() =>
					requestAnimationFrame(() => {
						if (document.activeElement === document.body) opener.focus({ preventScroll: true });
					})
				);
			}
		};
	});

	// Der Wechsel kann nicht auf die Antwort warten: erst abbrechen, nach „Verwerfen“ nachholen.
	// Beim Schließen oder Neuladen des Tabs fragt der Browser selbst, dort ist nichts Eigenes möglich.
	beforeNavigate((navigation) => {
		const { cancel, willUnload, to } = navigation;
		if (willUnload) {
			if (dirty) cancel();
			return;
		}
		if (isOwnNavigation(to?.url)) return;
		if (!panelDirty()) return whileLeaving(closePanel);
		cancel();
		mayLeavePanel().then((ok) => {
			if (!ok) return;
			whileLeaving(closePanel);
			if (navigation.type === 'popstate') history.go(navigation.delta);
			else if (to) goto(to.url);
		});
	});
</script>

<svelte:window
	onkeydown={(e) => {
		if (
			e.key !== 'Escape' ||
			e.defaultPrevented ||
			document.querySelector('.modal-open, dialog[open]')
		)
			return;
		// Sonst schließt dasselbe Esc die Rückfrage gleich wieder.
		e.preventDefault();
		leavePanel();
	}}
/>

<div
	bind:this={panel}
	role="dialog"
	aria-labelledby={titleId}
	tabindex="-1"
	class="side-panel bg-base-100 border-base-300 fixed inset-y-0 right-0 z-40 flex w-full flex-col border-l shadow-2xl outline-none sm:w-[30rem] xl:shadow-none"
>
	<header class="border-base-300 flex items-start gap-3 border-b px-5 py-4">
		<div class="min-w-0 flex-1">
			<h2 id={titleId} class="text-xl leading-7 font-bold break-words">{title}</h2>
			{#if subtitle}<p class="text-base-content/70 text-sm">{subtitle}</p>{/if}
		</div>
		<button
			type="button"
			class="btn btn-ghost btn-sm btn-square"
			onclick={leavePanel}
			aria-label="Schließen"
		>
			<i class="ph-bold ph-x text-lg" aria-hidden="true"></i>
		</button>
	</header>
	<div class="flex flex-1 flex-col gap-5 overflow-y-auto px-5 py-5">{@render children()}</div>
	{#if footer}
		<footer class="border-base-300 bg-base-100 flex items-center gap-2 border-t px-5 py-3">
			{@render footer()}
		</footer>
	{/if}
</div>
