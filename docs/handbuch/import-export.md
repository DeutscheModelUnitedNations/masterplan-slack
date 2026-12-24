# Import & Export

Bestehende Masterpläne lassen sich übernehmen, statt sie abzutippen, im gleichen Format wie die
bisherigen Google Sheets. Dafür brauchst du „Daten importieren“ bzw. „exportieren“. Beides steht unter
[Veranstaltungen & Daten](veranstaltungen).

## Quelle

- eine hochgeladene **.xlsx** (in Google Sheets: Datei → Herunterladen → Microsoft Excel), oder
- der **Link zu einem Google Sheet**, das per „Jeder mit dem Link“ freigegeben ist. Ist ein
  Service-Account eingerichtet, reicht es, das Sheet für dessen Adresse freizugeben; der Dialog zeigt
  sie an.

Vor dem Speichern zeigt der Dialog pro Blatt die erkannten Spalten und eine Vorschau; beides lässt sich
anpassen.

![Der Import-Dialog nach dem Einlesen: ein Blatt je Tag, dazu Personen, Orte und Gruppen](shot:import-vorschau)

## Aufbau der Datei

- **Ein Blatt pro Tag.** Zuerst die Kopfspalten `Uhrzeit`, `Bis`, `Programmpunkt`, `Ort`,
  `Team Info`, optional `Datum`, `Zeit-Hinweis` und `Tagesname`. Danach **eine Spalte pro Person** mit
  `1` (oder `x`) für „nimmt teil“. Spalten wie `Summe`, `Mapping` oder `Gruppe` zählen nicht als Person.
  Spalten, die der Import nicht kennt, nennt der Dialog unter „Nicht übernommen“.
- **Fahrten** haben zusätzlich einen `Start` (`Ort` ist das Ziel; in älteren Dateien heißt die Spalte
  `Startort`, das geht weiterhin) und optional ein `Fahrzeug`
  (Name wie unter [Fahrzeuge](fahrzeuge); unbekannte nennt der Dialog am Ende). Fahrer\*innen stehen als `F` statt `1`.
- Optional legt `Namen in Slack` je Fahrt fest, welche Namen die Slack-Nachricht nennt: `line` (keine),
  `driver` (nur Fahrer\*innen), `roles` (je nach Rolle) oder `all` (alle). In älteren Dateien heißt die Spalte
  `Fahrt-Details`, das geht weiterhin.
- **Verantwortliche** stehen bei Terminen, Aufgaben und Hinweisen als `V` statt `1`.
- Ein **Sternchen vor dem Titel** kennzeichnet einen Hinweis statt eines Termins, eine **Raute** (`#Spülen`)
  eine Aufgabe.
- Optional steht in `Benötigt`, wie viele Personen ein Termin oder eine Aufgabe mindestens braucht.
- Verschachtelte Orte mit Pfad: `Landtag › Plenarsaal`.
- Eine Spalte `Mapping`/`Gruppe` im Tagesblatt ordnet der Zeile Gruppen (`Vorstand;Presse`) oder
  `Alle` zu.
- Optional die Blätter **Gruppen** (Spalte A Gruppe, B Personen mit `;` getrennt), **Personen** (Name,
  E-Mail, optional Anwesenheit wie `2026-03-13 14:00 bis 2026-03-15; 2026-03-17`) und **Orte** (Name,
  Lat, Lng, Übergeordnet).

Uhrzeiten: `9:00`, `09:00`, `15,45` und `15.30` werden erkannt, `-` oder leer heißt „keine Uhrzeit“. Anderer
Text („danach“, „open end“) landet im **Zeit-Hinweis**.

## Was beim Import passiert

- Personen, Orte und Gruppen werden über den Namen zugeordnet, fehlende angelegt.
- Orte, die eine andere Veranstaltung angelegt und geteilt hat, ändert der Import nicht.
- E-Mails werden übernommen, wenn bei der Person noch keine steht, und nie geraten. Gehört eine Adresse schon jemand anderem, bricht der Import
  mit einer Meldung ab.
- Ein **erneuter Import ersetzt die Programmpunkte gleichnamiger Tage**. Planungsmodus, Startorte und
  der Stand für „Nur Änderungen“ bleiben; schon eingetragene Anwesenheit auch. Der Dialog
  fragt vorher nach, wenn dabei Programmpunkte wegfallen, die nicht in der Tabelle stehen (auch
  umbenannte), oder wenn Fahrten, ihr Status oder Fahrzeug, die Verbindung aufgeteilter Fahrten
  oder die Zahl benötigter Personen verloren gingen.
- Gibt es eine Gruppe in der Tabelle und in der App, gilt für die Zuordnung im Tagesblatt die aus der
  Tabelle. In der App kommen Mitglieder nur dazu, entfernt wird niemand.

## Export

Der Export schreibt eine `.xlsx` in genau diesem Format; sie taugt also als Vorlage für die nächste
Veranstaltung (Export → Import → Export ergibt dieselbe Datei). Mit Service-Account geht der Export auch
**direkt in ein Google Sheet**, das für dessen Adresse mit Bearbeitungszugriff freigegeben ist. Nach
einer Rückfrage wird der **ganze Inhalt ersetzt**.

> **Vorsicht mit Sheet-Links:** Der Service-Account ist für alle Projekte derselbe. Wer importieren
> oder exportieren darf, kann jedes für diese Adresse freigegebene Sheet lesen bzw. überschreiben,
> sofern der Link bekannt ist. Sheets nur so lange wie nötig freigeben und Links nicht herumreichen.
