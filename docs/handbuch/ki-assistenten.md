# KI-Assistenten

Ein KI-Assistent (Claude, ChatGPT, Claude Code …) kann mit dem Masterplan arbeiten, etwa Fragen
beantworten („Wer fährt Samstag früh?“) oder Programmpunkte anlegen. Er handelt **mit deinen Rechten,
nicht mehr**.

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
  noch keine Daten: Was der Assistent sieht und ändert, regeln deine übrigen Rechte.
- **Nur im Jahrgang:** Jeder Aufruf nennt eine Veranstaltung und läuft nur mit Rechten für deren
  Jahrgang, auch für Global Admins.
- **Personendaten:** Statt Namen sieht der Assistent erfundene Namen aus Tier und Pflanze mit den
  gleichen Anfangsbuchstaben („Anna Maria Müller“ → z. B. „Amsel Mangold“), E-Mails und Slack-Konten
  gar nicht. Der KI-Name ist für eine Person überall im Jahrgang gleich; treffen zwei Personen auf
  denselben, bekommt die später angelegte einen anderen mit denselben Anfangsbuchstaben. Wen der Assistent meint,
  findest du unter **„Personen“**: Die Suche kennt den KI-Namen, und er steht auch bei der Person,
  sofern du im Jahrgang „KI-Assistent: nutzen“ hast.
  Namen in Titeln und Notizen („Abholung Bruno“) ersetzt TMK-Bot genauso; passt ein einzelner Vor-
  oder Nachname zu mehreren Personen, steht dort „[Name]“. Namen, die TMK-Bot nicht kennt (etwa
  „Frau Schmidt“), bleiben stehen. Schreibt der Assistent einen solchen Text zurück, setzt TMK-Bot die
  echten Namen wieder ein. Kennzeichen sieht der Assistent nicht.
  Personen anlegen oder umbenennen, Rollen, Import und Veranstaltungen bleiben in der App.

## Freigabe in TMK-Bot

Was Teilnehmende erreicht (einen Tag aus dem Planungsmodus holen, Fahrt-Nachrichten auf „live“, echter
Versand), kann der Assistent **nicht selbst auslösen**. Stehen die Fahrt-Nachrichten schon auf „live“, gilt
das auch für jede Änderung an einer Fahrt, denn die Mitfahrenden bekommen sie per Slack: Uhrzeit, Orte,
Fahrzeug, Einteilung, Verspätung, Abfahrt und Ankunft. Er gibt dir einen Link auf eine Freigabe-Seite
in TMK-Bot. Dort steht, was passiert und bei Slack-Versand an wen; erst dein Klick auf **„Freigeben“**
führt es aus.

- Ein „Ja“ im Chat reicht nicht.
- Die Seite siehst nur du, sie gilt 24 Stunden und lässt sich nur einmal entscheiden.
- Echt verschickt wird nur an Personen mit sicherem Slack-Treffer.

## Protokoll

Jeder Aufruf steht im Protokoll des Jahrgangs: deine eigenen mit „nutzen“, alle mit „Protokoll
ansehen“.
