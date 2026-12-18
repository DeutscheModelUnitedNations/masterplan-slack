<script lang="ts">
	import '../app.css';
	import { Toaster } from 'svelte-sonner';
	import DialogHost from '$lib/components/DialogHost.svelte';
	import { theme } from '$lib/utils/theme.svelte';
	import favicon from '$lib/assets/favicon.svg';

	let { children } = $props();
</script>

<svelte:head>
	<link rel="icon" href={favicon} />
</svelte:head>

{@render children()}
<DialogHost />
<Toaster
	style="font-family: inherit"
	theme={theme.resolved}
	richColors
	closeButton
	position="top-center"
	duration={8000}
	containerAriaLabel="Meldungen"
/>
