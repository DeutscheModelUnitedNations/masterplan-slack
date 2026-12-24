<!-- Fremder Plan ohne das nötige Recht: Agenda und Ping bewachen die Tür. „Anklopfen“ ist nur zum Spaß. -->
<script lang="ts">
	import Mascots from './Mascots.svelte';

	const LINES = [
		[
			'Halt, Klemmbrett-Kontrolle! Für diesen Plan stehst du nicht auf meiner Liste.',
			'Ich hab es auch versucht. Hier kommt nicht einmal die Luftpost durch.'
		],
		['Wer ist da?', 'Sag bloß nicht „niemand“. Agenda trägt das sonst als Teammitglied ein.'],
		[
			'Anklopfen steht heute nicht auf der Tagesordnung.',
			'Dann stelle ich einen Antrag zur Geschäftsordnung!'
		],
		[
			'Antrag abgelehnt. Es fehlt die Zweidrittelmehrheit.',
			'Wir haben zu zweit abgestimmt. Das war knapp.'
		],
		['Bestechung mit Fisch? … Nein. Auch nicht mit Fisch.', 'Das hat jetzt aber lange gedauert.'],
		[
			'Frag das Orga-Team nach dem Recht. Dann mache ich dir persönlich auf.',
			'Soll ich die Nachricht überbringen? Ach nein, ich bin ja im Dienst.'
		]
	];
	let knocks = $state(0);
	const line = $derived(LINES[knocks % LINES.length]);
</script>

<section class="flex max-w-3xl flex-col items-center gap-8 self-center py-6">
	<div class="flex flex-col items-center gap-2 text-center">
		<h2 class="text-2xl font-bold">Dieser Plan bleibt für dich zu</h2>
		<p class="text-base-content/75 max-w-prose">
			Dir fehlt das Recht „Personen: „Mein Plan“ anderer ansehen“. Das Orga-Team kann es dir geben.
		</p>
	</div>
	<div class="w-full" aria-live="polite">
		{#key knocks}<div class={knocks ? 'knock' : ''}>
				<Mascots agenda={line[0]} ping={line[1]} />
			</div>{/key}
	</div>
	<div class="flex flex-wrap justify-center gap-3">
		<a class="btn btn-primary" href="/plan">Zu „Mein Plan“</a>
		<button class="btn btn-outline" onclick={() => knocks++}>
			<i class="ph-duotone ph-hand-fist" aria-hidden="true"></i> Anklopfen
		</button>
	</div>
</section>

<style>
	/* Die Tür wackelt */
	@media (prefers-reduced-motion: no-preference) {
		.knock {
			animation: knock 0.35s ease-out;
		}
	}
	@keyframes knock {
		20%,
		60% {
			transform: translateX(-5px);
		}
		40%,
		80% {
			transform: translateX(5px);
		}
	}
</style>
