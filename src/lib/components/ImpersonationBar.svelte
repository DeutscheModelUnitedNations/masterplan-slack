<!-- Bleibt oben stehen, solange ein*e Global Admin als andere Person angemeldet ist. -->
<script lang="ts">
	import { toast } from 'svelte-sonner';

	let { email }: { email: string | null } = $props();
	let busy = $state(false);
	let height = $state(0);
	// Platz für die klebenden Tage darunter (.day-strip in app.css)
	$effect(() => {
		document.documentElement.style.setProperty('--bar-height', `${height}px`);
		return () => document.documentElement.style.removeProperty('--bar-height');
	});

	async function stop() {
		busy = true;
		const ok = await fetch('/api/impersonation', { method: 'DELETE' }).then(
			(r) => r.ok,
			() => false
		);
		if (ok) return location.assign('/');
		busy = false;
		toast.error('Beenden hat nicht geklappt. Bitte noch einmal versuchen oder abmelden.');
	}
</script>

<div
	bind:offsetHeight={height}
	role="status"
	class="bg-warning text-warning-content sticky top-0 z-40 flex flex-wrap items-center justify-between gap-x-6 gap-y-2 px-4 py-2 text-sm sm:px-8"
>
	<span>
		<i class="ph-duotone ph-mask-happy" aria-hidden="true"></i>
		Du bist als <strong>{email}</strong> angemeldet.
		<span class="max-sm:hidden">
			Es gelten nur die Berechtigungen dieser Person. Gesperrt sind echter Slack-Versand, Rollen,
			KI-Zugang, Freigaben, Getränkestriche und Kalender-Abo, ebenso das Abhaken von Fahrten,
			solange es echte Slack-Nachrichten auslöst.
		</span>
	</span>
	<button class="btn btn-sm" onclick={stop} disabled={busy}>Beenden</button>
</div>
