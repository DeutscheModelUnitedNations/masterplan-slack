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
</script>

<svelte:window
	onclick={(e) => {
		if (open && !root.contains(e.target as Node)) open = false;
	}}
/>
<!-- svelte-ignore a11y_no_noninteractive_element_interactions -->
<details
	bind:this={root}
	bind:open
	ontoggle={(e) => e.currentTarget.open && onopen?.()}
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
		class="menu dropdown-content bg-base-100 border-base-300 z-30 mt-1 w-64 border p-1 shadow-lg"
		onclick={(e) => (e.target as HTMLElement).closest('button,a') && (open = false)}
	>
		{@render children()}
	</ul>
</details>
