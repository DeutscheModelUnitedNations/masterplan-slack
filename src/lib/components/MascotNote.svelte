<!-- Leerer Bereich in einer Arbeitsansicht: zuerst, was fehlt und was zu tun ist (Inhalt), darunter ein Satz von
     Agenda oder Ping. Für ganze Seiten: MascotScene. -->
<script lang="ts">
	import type { Snippet } from 'svelte';

	let { who, quip, children }: { who: 'agenda' | 'ping'; quip: string; children: Snippet } =
		$props();
</script>

<div class="bg-base-200 flex max-w-prose items-center gap-4 p-5">
	<img src="/maskottchen/{who}-kopf.png" alt="" class="size-16 shrink-0" />
	<div class="flex min-w-0 flex-col gap-1.5">
		<p>{@render children()}</p>
		<p class="text-base-content/75 text-sm">
			<strong>{who === 'agenda' ? 'Agenda' : 'Ping'}:</strong> „{quip}“
		</p>
	</div>
</div>
