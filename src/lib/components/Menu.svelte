<!-- Aufklappmenü (daisyUI-dropdown auf <details>), das sich beim Klick daneben, nach einer Auswahl und mit Esc schließt. -->
<script lang="ts">
	import type { Snippet } from 'svelte';

	let {
		label,
		trigger,
		children,
		end = true,
		class: cls = 'btn btn-outline btn-sm',
		onopen
	}: {
		label: string;
		trigger: Snippet;
		children: Snippet;
		end?: boolean;
		class?: string;
		// Beim Aufklappen, z.B. um den Inhalt frisch zu laden
		onopen?: () => void;
	} = $props();
	let open = $state(false);
	let root: HTMLDetailsElement;
	let list: HTMLUListElement;

	// Fest im Fenster statt im umgebenden Kasten: sonst schneidet z.B. der scrollende Inhalt des
	// Seitenpanels das Menü ab. Bleibt im Fenster und klappt nach oben, wenn unten kein Platz ist.
	function place() {
		if (!root.open) return;
		const button = root.querySelector('summary')!.getBoundingClientRect();
		const { offsetWidth: width, offsetHeight: height } = list;
		const left = end ? button.right - width : button.left;
		const below = button.bottom + 4;
		const fits = below + height <= innerHeight - 8;
		list.style.left = `${Math.max(8, Math.min(left, document.documentElement.clientWidth - width - 8))}px`;
		list.style.top = `${fits ? below : Math.max(8, button.top - height - 4)}px`;
	}
</script>

<svelte:window
	onclick={(e) => {
		if (open && !root.contains(e.target as Node)) open = false;
	}}
	onresize={place}
	onscrollcapture={place}
/>
<!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
<details
	bind:this={root}
	bind:open
	ontoggle={() => {
		place();
		if (root.open) onopen?.();
	}}
	class="dropdown {end ? 'dropdown-end' : ''}"
	onkeydown={(e) => {
		if (e.key !== 'Escape' || !open) return;
		e.preventDefault();
		open = false;
		root.querySelector('summary')?.focus();
	}}
>
	<summary class="{cls} list-none" aria-label={label}>{@render trigger()}</summary>
	<!-- svelte-ignore a11y_click_events_have_key_events -->
	<!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
	<ul
		bind:this={list}
		class="menu dropdown-content bg-base-100 border-base-300 z-30 w-64 border p-1 shadow-lg"
		style="position: fixed; inset: auto"
		onclick={(e) => {
			if (!(e.target as HTMLElement).closest('button,a')) return;
			open = false;
			// Was danach aufgeht (Panel, Rückfrage), gibt den Fokus hierher zurück
			root.querySelector('summary')?.focus();
		}}
	>
		{@render children()}
	</ul>
</details>
