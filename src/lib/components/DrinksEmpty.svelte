<!-- „Meine Getränke“, bevor das Orga-Team Sorten eingetragen hat: ein leerer Kühlschrank. -->
<script lang="ts">
	import MascotScene from './MascotScene.svelte';

	const LINES: [string, string][] = [
		[
			'Bestandsaufnahme: null Sorten, null Striche. Sauberer war eine Abrechnung noch nie.',
			'Ich bin extra hergeflogen. Mit Durst.'
		],
		[
			'Kühlschrank geöffnet. Inhalt: Licht.',
			'Immerhin geht es an. Schau mal, ob es beim Zumachen auch wieder ausgeht!'
		],
		[
			'Ich habe nachgezählt. Es sind immer noch null.',
			'Zählt der Eiswürfel da hinten? Der sieht einsam aus.'
		],
		[
			'Bitte nicht so oft öffnen, sonst wird das Nichts warm.',
			'Lauwarmes Nichts. Das trinkt ja niemand.'
		],
		[
			'Ich beantrage die Aufnahme von Getränken auf die Tagesordnung.',
			'Ich unterstütze den Antrag. Und zwar sehr!'
		],
		[
			'Als Pinguin muss ich sagen: Die Temperatur ist tadellos.',
			'Komm da raus, Agenda. Der Kühlschrank ist für die Getränke.'
		]
	];
</script>

<MascotScene
	title="Der Kühlschrank ist noch leer"
	text="Sobald das Orga-Team Sorten einträgt, machst du hier deine Striche."
	lines={LINES}
	action="Kühlschrank öffnen"
	icon="ph-snowflake"
/>
