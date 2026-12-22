<!-- Bleibt oben stehen, solange ein*e Global Admin als andere Person angemeldet ist. -->
<script lang="ts">
	import { toast } from 'svelte-sonner';

	let { email }: { email: string | null } = $props();
	let busy = $state(false);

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
	role="status"
	class="bg-warning text-warning-content sticky top-0 z-40 flex flex-wrap items-center justify-between gap-x-6 gap-y-2 px-4 py-2 text-sm sm:px-8"
>
	<span>
		<i class="ph-duotone ph-mask-happy" aria-hidden="true"></i>
		Du bist als <strong>{email}</strong> angemeldet.
		<span class="max-sm:hidden">
			Es gelten nur die Rechte dieser Person; echter Slack-Versand, Rollen und KI-Zugang sind
			gesperrt.
		</span>
	</span>
	<button class="btn btn-sm" onclick={stop} disabled={busy}>Beenden</button>
</div>
