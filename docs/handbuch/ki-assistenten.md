# KI-Assistenten

Ein KI-Assistent (Claude, ChatGPT, Claude Code …) kann mit dem Masterplan arbeiten, etwa Fragen
beantworten („Wer fährt Samstag früh?“) oder Programmpunkte anlegen. Er handelt **mit deinen Berechtigungen, nicht mehr**.

![Die Ansicht „KI-Zugang“](shot:ki-zugang)

## Verbinden

Die Ansicht **„KI-Zugang“** zeigt die Adresse und eine Anleitung zum Verbinden, deine Verbindungen
und das Protokoll. Du meldest dich
im Assistenten mit deinem **GUARD-Konto** an, demselben wie hier. Claude braucht nur die Adresse; verlangt
ein anderer Assistent eine Client-ID, bekommst du sie von den Global Admins.

**„Trennen“** wirkt sofort und bleibt, bis du bei der Verbindung auf **„Wieder zulassen“** klickst.

## Was der Assistent darf

- **Berechtigungen:** „KI-Assistent: nutzen“ schaltet den Zugang für einen Jahrgang frei, „Protokoll
  ansehen“ das Protokoll aller Aufrufe dort. Beide stehen in keiner Startrolle. „Nutzen“ allein zeigt
  noch keine Daten: Was der Assistent sieht und ändert, regeln deine übrigen Berechtigungen.
- **Nur im Jahrgang:** Jeder Aufruf nennt eine Veranstaltung und läuft nur mit Berechtigungen für deren
  Jahrgang, auch für Global Admins.
- **Personendaten:** Statt der Namen sieht der Assistent erfundene aus Tier und Pflanze, mit den gleichen
  Anfangsbuchstaben („Anna Maria Müller“ → z. B. „Amsel Mangold“). E-Mail-Adressen, Slack-Konten und
  Kennzeichen sieht er nie.
- **KI-Namen:** Der erfundene Name einer Person ist überall im Jahrgang gleich. Träfen zwei Personen auf
  denselben, bekommt die später angelegte einen anderen mit denselben Anfangsbuchstaben. Wen der Assistent
  meint, findest du unter **„Personen“**: Die Suche kennt den KI-Namen, und er steht auch bei der Person.
  Dafür brauchst du im Jahrgang „KI-Assistent: nutzen“.
- **Namen in Titeln und Notizen** („Abholung Bruno“) ersetzt TMK-Bot genauso. Passt ein einzelner Vor-
  oder Nachname zu mehreren Personen, steht dort „[Name]“. Namen, die TMK-Bot nicht kennt (etwa
  „Frau Schmidt“), bleiben stehen. Schreibt der Assistent einen solchen Text zurück, setzt TMK-Bot die
  echten Namen wieder ein.
- **Nur in der App:** Personen anlegen, umbenennen, löschen oder zusammenführen, Rollen, Importe,
  Veranstaltungen, Papierkorb und Getränkeliste.

## Freigabe in TMK-Bot

Was Teammitglieder direkt erreicht, kann der Assistent **nicht selbst auslösen**:

- den Planungsmodus eines Tages ausschalten oder einen Tag ohne ihn anlegen,
- Nachrichten zu Fahrten auf „An alle Eingeteilten“ stellen,
- echt per Slack verschicken,
- eine Fahrt anlegen, ändern oder löschen, solange die Nachrichten zu Fahrten an alle Eingeteilten gehen,
  denn sie bekommen die Änderung per Slack. Das gilt für Uhrzeit, Orte, Fahrzeug, Einteilung, Verspätung,
  Abfahrt und Ankunft. Schon angekündigte Fahrten brauchen die Freigabe auch nach dem Ausschalten noch
  24 Stunden lang.

Er gibt dir einen Link auf eine Freigabe-Seite
in TMK-Bot. Dort steht, was passiert, und beim Slack-Versand auch, an wen. Erst dein Klick
auf **„Freigeben“** führt es aus.

- Ein „Ja“ im Chat reicht nicht.
- Die Seite siehst nur du, sie gilt 24 Stunden und lässt sich nur einmal entscheiden.
- Echt verschickt wird nur an Personen mit sicherem Slack-Treffer.

## Protokoll

Jeder Aufruf steht im Protokoll des Jahrgangs: deine eigenen mit „nutzen“, alle mit „Protokoll
ansehen“.
