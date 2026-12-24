<!-- Fremder Plan ohne das nötige Recht: Agenda und Ping bewachen die Tür. -->
<script lang="ts">
	import MascotScene from './MascotScene.svelte';

	const LINES: [string, string][] = [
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
			'Frag das Orga-Team nach der Berechtigung. Dann mache ich dir persönlich auf.',
			'Soll ich die Nachricht überbringen? Ach nein, ich bin ja im Dienst.'
		]
	];
</script>

<MascotScene
	title="Dieser Plan bleibt für dich zu"
	text="Dir fehlt die Berechtigung „Personen: „Mein Plan“ anderer ansehen“. Das Orga-Team kann sie dir geben."
	lines={LINES}
	action="Anklopfen"
	icon="ph-hand-fist"
>
	<a class="btn btn-primary" href="/plan">Zu „Mein Plan“</a>
</MascotScene>
