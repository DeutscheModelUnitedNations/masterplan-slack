// Kurze Hilfe je Ansicht: aufklappbar unter dem Seitenkopf (PageHead) und als Rundgang (#lib/tour).
// Ausführlich: das Handbuch (docs/handbuch, /hilfe).
import type { View } from './types';

export interface Tip {
	title: string;
	text: string;
	// data-tour="…" des Elements, auf das der Rundgang zeigt; fehlt es gerade, steht der Schritt in der Mitte
	at?: string;
}
export const HELP: Partial<Record<View, Tip[]>> = {
	plan: [
		{
			title: 'Dein Plan',
			text: 'Hier steht alles, wofür du eingeteilt bist. Deine anderen Veranstaltungen, auch aus früheren Jahren, wählst du in der Seitenleiste (am Handy im Menü).',
			at: 'veranstaltung'
		},
		{
			title: 'Jetzt',
			text: '„Jetzt“ und „Als Nächstes“ oben zeigen, was gerade läuft.',
			at: 'jetzt'
		},
		{
			title: 'Fahrten abhaken',
			text: 'Bei Fahrten hakst du „losgefahren“ und „angekommen“ selbst ab und meldest Verspätungen.'
		},
		{
			title: 'Anwesenheit und Kalender',
			text: 'Oben unter „Anwesenheit“ trägst du ein, wann du da bist. „Kalender-Abo“ bringt den Plan in deinen Kalender. Bei wenig Platz stehen beide unter „Mehr“.',
			at: 'aktionen'
		}
	],
	'meine-getraenke': [
		{
			title: 'Strich machen',
			text: 'Etwas genommen? Tipp bei der Sorte auf „Strich“. Der Pfeil daneben nimmt deinen letzten Strich zurück.',
			at: 'sorten'
		},
		{
			title: 'Summe',
			text: 'Unten steht, was zusammenkommt. Ist die Liste geschlossen, ändert sich kein Strich mehr. Bezahlt wird außerhalb der App.',
			at: 'summe'
		},
		{
			title: 'Für andere',
			text: 'Unter „Strich für jemand anderes“ wählst du die Person und tippst auf die Sorte. Das zählt bei ihr, deine Liste oben ändert sich nicht.',
			at: 'fuer'
		}
	],
	ablauf: [
		{
			title: 'Liste oder Kalender',
			text: 'Im Kalender verschiebst du Programmpunkte mit der Maus und vergleichst zwei Personen, Gruppen oder Orte nebeneinander.',
			at: 'ansicht'
		},
		{
			title: 'Programmpunkte',
			text: 'Ein Programmpunkt ist ein Termin (man muss da sein), eine Aufgabe (wie ein Termin, zählt mit, wer wie oft dran war), ein Hinweis (nur zur Info) oder ein Shuttle (eine Fahrt mit Start und Ziel).',
			at: 'aktionen'
		},
		{
			title: 'Planungsmodus',
			text: 'Ein neuer Tag startet im Planungsmodus: Nur das Orga-Team sieht ihn, und per Slack geht er nur an den Test-Channel. Schalte ihn aus, wenn der Tag fertig ist.',
			at: 'tage'
		},
		{
			title: 'Gruppen einteilen',
			text: 'Gruppen und „Alle“ teilen viele Personen auf einmal ein. Abwesende sind ausgegraut.'
		},
		{
			title: 'Warnungen',
			text: 'Warnungen über dem Tag zeigen z. B. zwei Programmpunkte zur gleichen Zeit, falsche Orte und Fahrzeugprobleme. „Lösen“ schlägt vor, was hilft, „Öffnen“ zeigt den Kalender nebeneinander.',
			at: 'warnungen'
		}
	],
	lage: [
		{
			title: 'Wo ist jemand?',
			text: 'Wo jemand ist, bestimmen die Fahrten, nicht die übrigen Programmpunkte: Der Tag beginnt am Startort, danach zählt, was abgehakt ist.'
		},
		{
			title: 'Ansichten',
			text: '„Jetzt“ zeigt den Bildfahrplan, wer wo ist, die nächsten Fahrten und Warnungen. Im Bildfahrplan ist jede Fahrt eine Linie: von links nach rechts die Uhrzeit, von oben nach unten die Orte. Ziehst du im Bildfahrplan, siehst du eine andere Uhrzeit.',
			at: 'ansicht'
		},
		{
			title: 'Startorte',
			text: 'Startorte setzt du im Tab „Startorte“, auch für ganze Gruppen.',
			at: 'ansicht'
		},
		{
			title: 'Warnungen',
			text: 'Stummgeschaltete Warnungen kommen wieder, sobald sich die beteiligten Daten ändern.',
			at: 'warnungen'
		}
	],
	personen: [
		{
			title: 'Ein Jahrgang, eine Liste',
			text: 'Personen gehören zum Jahrgang: VBT und Konferenz teilen sie sich.',
			at: 'liste'
		},
		{
			title: 'E-Mail',
			text: 'Nur wer eine E-Mail hat, sieht nach dem Login den eigenen Plan. Auch in Slack wird man darüber sicher gefunden, solange kein Slack-Konto gespeichert ist. „Ohne E-Mail“ zeigt, wem sie fehlt.'
		},
		{
			title: 'Anwesenheit',
			text: 'Anwesenheit: Ohne Eintrag gilt jemand als immer anwesend. „Anwesenheit festlegen“ ändert mehrere Personen auf einmal.',
			at: 'aktionen'
		}
	],
	gruppen: [
		{
			title: 'Gemeinsam einteilen',
			text: 'Eine Gruppe teilt im Ablaufplan mehrere Personen mit einem Klick ein. Einzelne lassen sich danach wieder abwählen.',
			at: 'aktionen'
		},
		{
			title: 'Sichtbar in',
			text: '„Sichtbar in“ bestimmt, ob die Gruppe nur hier oder im ganzen Jahrgang gilt.'
		}
	],
	orte: [
		{
			title: 'Orte und Räume',
			text: 'Orte lassen sich verschachteln (Landtag › Plenarsaal). Ohne eigene Position gilt die des übergeordneten Orts.',
			at: 'aktionen'
		},
		{ title: 'Karte', text: 'Mit Kartenposition gibt es Karte, Route und Fahrtzeit für Fahrten.' },
		{
			title: 'Sichtbar in',
			text: '„Sichtbar in“ bestimmt, ob ein Ort nur hier, im Jahrgang oder im ganzen Projekt gilt.'
		}
	],
	versand: [
		{
			title: 'Vor dem Versand prüfen',
			text: 'Die Liste zeigt, was an dem Tag noch offen ist: Warnungen, Fahrten ohne Fahrer*in, Personen ohne E-Mail oder mit leerem Tag.',
			at: 'checkliste'
		},
		{
			title: 'Erst testen',
			text: 'Schick zuerst an den Test-Channel. Erst „Direktnachrichten“ schreibt die Personen an, nach einer Rückfrage.',
			at: 'erstellen'
		},
		{
			title: 'Zuordnung prüfen',
			text: '„Zuordnung prüfen“ zeigt alle ohne sicheren Slack-Treffer. Ein unsicherer Treffer kann eine andere Person sein: korrigieren oder ausschließen.'
		},
		{
			title: 'Nur Änderungen',
			text: '„Nur Änderungen“ schickt nur, was sich seit dem letzten Versand geändert hat. Test und echter Versand zählen getrennt.',
			at: 'erstellen'
		},
		{
			title: 'Planungsmodus',
			text: 'Tage im Planungsmodus gehen nur an den Test-Channel.',
			at: 'tage'
		}
	],
	daten: [
		{
			title: 'Import',
			text: 'Der Import liest eine .xlsx oder ein Google Sheet im Format des Masterplans und zeigt vorher eine Vorschau.',
			at: 'masterplan'
		},
		{
			title: 'Noch einmal importieren',
			text: 'Ein erneuter Import ersetzt die Programmpunkte gleichnamiger Tage. Fallen dabei Programmpunkte weg oder gehen Angaben zu Fahrten verloren, fragt der Dialog vorher nach.',
			at: 'masterplan'
		},
		{
			title: 'Export',
			text: 'Der Export schreibt dasselbe Format, er taugt also auch als Vorlage für die nächste Veranstaltung.',
			at: 'masterplan'
		}
	],
	getraenke: [
		{
			title: 'Sorten',
			text: 'Eine Sorte ist kostenlos oder zum Selbstzahlen. Der Preis darf auch erst nach der Veranstaltung kommen.',
			at: 'sorten'
		},
		{
			title: 'Striche',
			text: 'Alle machen ihre Striche unter „Meine Getränke“ am eigenen Handy, auch für andere. Der Aushang mit QR-Code führt direkt dorthin.'
		},
		{
			title: 'Abrechnung',
			text: 'Schließ zuerst die Liste, dann ändern sich keine Striche mehr. Die Abrechnung lässt sich kopieren oder als Excel-Datei laden. Bezahlt wird außerhalb der App.',
			at: 'abrechnung'
		}
	],
	rollen: [
		{
			title: 'Rollen und Zuweisungen',
			text: 'Eine Rolle bündelt Berechtigungen. Zugewiesen wird sie per E-Mail, für alle Veranstaltungen oder einen Jahrgang.',
			at: 'zuweisungen'
		},
		{
			title: 'Nur, was du selbst darfst',
			text: 'Du kannst nur vergeben und entziehen, was du im jeweiligen Bereich selbst hast.',
			at: 'rollen'
		},
		{ title: 'Ohne Rolle', text: 'Ohne Rolle sieht man nur „Mein Plan“ und „Meine Getränke“.' }
	],
	'ki-zugang': [
		{
			title: 'Deine Berechtigungen',
			text: 'Der Assistent arbeitet mit deinen Berechtigungen, nur im Jahrgang der jeweiligen Veranstaltung.',
			at: 'verbinden'
		},
		{
			title: 'Namen und E-Mails',
			text: 'Statt der Namen sieht er erfundene, z. B. „Amsel Mangold“. E-Mail-Adressen sieht er nie. Personen anlegen oder umbenennen, Rollen und Importe bleiben in der App.'
		},
		{
			title: 'Du stimmst zu',
			text: 'Was Teammitglieder direkt erreicht, löst er nicht selbst aus. Er gibt dir einen Link, und erst dein Klick auf „Freigeben“ führt es aus.'
		},
		{
			title: 'Trennen und Protokoll',
			text: '„Trennen“ wirkt sofort. Das Protokoll zeigt jeden Aufruf.',
			at: 'verbindungen'
		}
	]
};
