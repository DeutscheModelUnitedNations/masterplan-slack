<script lang="ts">
	import '../app.css';
	import '@phosphor-icons/web/duotone/style.css';
	import '@phosphor-icons/web/fill/style.css';
	import '@phosphor-icons/web/bold/style.css';
	import { Toaster } from 'svelte-sonner';
	import DialogHost from '#lib/components/DialogHost.svelte';
	import { theme } from '#lib/utils/theme.svelte.ts';

	let { children } = $props();
</script>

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
