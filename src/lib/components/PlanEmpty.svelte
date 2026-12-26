<!-- „Mein Plan“, solange die Person noch nirgends eingeteilt ist. -->
<script lang="ts">
	import MascotScene from './MascotScene.svelte';

	const LINES: [string, string][] = [
		[
			'Ich habe jede Zeile geprüft. Dein Name kommt noch nicht vor.',
			'Das heißt: Du hast frei! Genieß es, solange es geht.'
		],
		[
			'Klemmbrett geschüttelt. Herausgefallen: ein Bleistift.',
			'Und ein Fischbrötchen. Agenda, möchtest du dazu etwas sagen?'
		],
		[
			'Kein Kommentar zum Fischbrötchen. Zurück zur Tagesordnung.',
			'Die ist leer. Darum geht es doch gerade.'
		],
		[
			'Ein leerer Plan ist auch ein Plan. Sehr übersichtlich.',
			'Und du kommst garantiert nirgends zu spät.'
		],
		[
			'Bitte nicht so fest schütteln, da hängen noch andere Pläne dran.',
			'Mir ist auch schon ganz schwindelig.'
		]
	];
</script>

<MascotScene
	title="Für dich ist noch nichts eingetragen"
	text="Sobald das Orga-Team dich einteilt, erscheint dein Plan hier."
	lines={LINES}
	action="Klemmbrett schütteln"
	icon="ph-clipboard-text"
/>
