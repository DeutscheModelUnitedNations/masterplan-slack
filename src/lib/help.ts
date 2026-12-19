// Kurze Hilfe je Ansicht, aufklappbar unter dem Seitenkopf (PageHead). Ausführlich: das Handbuch (docs/handbuch, /hilfe).
import type { View } from './types';

export const HELP: Partial<Record<View, string[]>> = {
	plan: [
		'Hier steht alles, wofür du eingeteilt bist. Andere Veranstaltungen deines Jahrgangs wählst du links.',
		'„Jetzt“ und „Als Nächstes“ oben zeigen, was gerade läuft.',
		'Bei Shuttles hakst du „losgefahren“ und „angekommen“ selbst ab und meldest Verspätungen.',
		'Unter „Anwesenheit“ trägst du ein, wann du da bist. Das Kalender-Abo bringt den Plan in deinen Kalender.'
	],
	ablauf: [
		'Ein Programmpunkt ist ein Termin (man muss da sein) oder ein Hinweis (nur zur Info). Mit Startort wird er zum Shuttle.',
		'Ein Tag im Planungsmodus ist nur für das Orga-Team sichtbar und geht nicht per Slack raus. Schalte ihn aus, wenn der Tag fertig ist.',
		'Gruppen und „Alle“ teilen viele Personen auf einmal ein. Abwesende sind ausgegraut.',
		'Warnungen über dem Tag zeigen Doppelbelegungen, falsche Orte und Fahrzeugprobleme.'
	],
	lage: [
		'Wo jemand ist, bestimmen die Shuttles, nicht die Termine: Der Tag beginnt am Startort, danach zählt, was abgehakt ist.',
		'„Jetzt“ zeigt den Bildfahrplan, wer wo ist, die nächsten Fahrten und Warnungen. Ziehen im Fahrplan zeigt eine andere Uhrzeit.',
		'Startorte setzt du im Tab „Startorte“, auch für ganze Gruppen.',
		'Stummgeschaltete Warnungen kommen wieder, sobald sich die beteiligten Daten ändern.'
	],
	personen: [
		'Personen gehören zum Jahrgang: VBT und Konferenz teilen sie sich.',
		'Nur wer eine E-Mail hat, sieht nach dem Login den eigenen Plan und wird in Slack sicher gefunden. „Ohne E-Mail“ zeigt, wem sie fehlt.',
		'Anwesenheit: Ohne Eintrag gilt jemand als immer da. „Anwesenheit festlegen“ ändert mehrere Personen auf einmal.'
	],
	gruppen: [
		'Eine Gruppe teilt im Ablaufplan mehrere Personen mit einem Klick ein. Einzelne lassen sich danach wieder abwählen.',
		'Die Reichweite bestimmt, ob die Gruppe nur hier oder im ganzen Jahrgang gilt.'
	],
	orte: [
		'Orte lassen sich verschachteln (Landtag › Plenarsaal). Ohne eigene Position gilt die des übergeordneten Orts.',
		'Mit Kartenposition gibt es Karte, Route und Fahrtzeit für Shuttles.',
		'Die Reichweite bestimmt, ob ein Ort nur hier, im Jahrgang oder im ganzen Projekt gilt.'
	],
	versand: [
		'Schick zuerst an den Test-Channel. Erst „Direktnachrichten“ schreibt die Personen an, nach einer Rückfrage.',
		'„Zuordnung prüfen“ zeigt alle ohne sicheren Slack-Treffer. Ein unsicherer Treffer kann eine andere Person sein: korrigieren oder ausschließen.',
		'„Nur Änderungen“ schickt nur, was sich seit dem letzten Versand geändert hat. Test und echter Versand zählen getrennt.',
		'Tage im Planungsmodus gehen nur an den Test-Channel.'
	],
	daten: [
		'Der Import liest eine .xlsx oder ein Google Sheet im Format des Masterplans und zeigt vorher eine Vorschau.',
		'Ein erneuter Import ersetzt die Programmpunkte gleichnamiger Tage. Geht dabei etwas verloren, fragt der Dialog nach.',
		'Der Export schreibt dasselbe Format, er taugt also auch als Vorlage für die nächste Veranstaltung.'
	],
	rollen: [
		'Eine Rolle bündelt Berechtigungen. Zugewiesen wird sie per E-Mail, für alle Veranstaltungen oder einen Jahrgang.',
		'Du kannst nur vergeben und entziehen, was du im jeweiligen Bereich selbst hast.',
		'Wer keine Rolle hat, sieht nur „Mein Plan“.'
	],
	'ki-zugang': [
		'Der Assistent arbeitet mit deinen Rechten, nur im Jahrgang der jeweiligen Veranstaltung.',
		'Namen sieht er gekürzt, E-Mails nie. Personen, Rollen und Importe bleiben in der App.',
		'Was Teilnehmende erreicht, zeigt er dir erst als Vorschau und führt es nach deiner Zustimmung aus.',
		'„Trennen“ wirkt sofort. Das Protokoll zeigt jeden Aufruf.'
	]
};
