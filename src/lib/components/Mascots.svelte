<!-- Agenda und Ping nebeneinander, jede Figur mit einer Sprechblase (Fehlerseite, gesperrter Plan). -->
<script lang="ts">
	let { agenda, ping }: { agenda: string; ping: string } = $props();
</script>

<div class="grid w-full grid-cols-2 items-end gap-4 sm:gap-10">
	<figure class="flex flex-col items-center gap-3">
		<blockquote class="bubble">{agenda}</blockquote>
		<img
			src="/maskottchen/agenda.webp"
			alt="Agenda, der Pinguin mit Bauhelm und Klemmbrett"
			class="h-40 w-auto sm:h-52"
		/>
		<figcaption class="text-sm font-bold">Agenda</figcaption>
	</figure>
	<figure class="flex flex-col items-center gap-3">
		<blockquote class="bubble">{ping}</blockquote>
		<img
			src="/maskottchen/ping.webp"
			alt="Ping, die Taube mit Briefumschlag"
			class="h-40 w-auto sm:h-52"
		/>
		<figcaption class="text-sm font-bold">Ping</figcaption>
	</figure>
</div>

<style>
	.bubble {
		position: relative;
		display: grid;
		place-content: center;
		width: 100%;
		min-height: 7rem;
		padding: 0.75rem 1rem;
		border: 1px solid var(--color-base-300);
		border-radius: 1rem;
		background: var(--color-base-200);
		font-size: 0.95rem;
		line-height: 1.4;
		text-align: center;
	}
	/* Spitze der Sprechblase nach unten zur Figur */
	.bubble::after {
		position: absolute;
		bottom: -0.55rem;
		left: 50%;
		width: 1rem;
		height: 1rem;
		border-right: 1px solid var(--color-base-300);
		border-bottom: 1px solid var(--color-base-300);
		background: var(--color-base-200);
		content: '';
		transform: translateX(-50%) rotate(45deg);
	}
</style>
