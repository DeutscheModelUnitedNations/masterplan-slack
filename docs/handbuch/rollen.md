# Rollen und Berechtigungen

Was jemand in TMK-Bot sieht und darf, regeln **Rollen**. Eine Rolle bündelt einzelne Berechtigungen
und wird per E-Mail zugewiesen. Wer keine Rolle hat, sieht nur [Mein Plan](mein-plan)
und [Meine Getränke](getraenkeliste).

![Die Ansicht „Rollen“ mit Rollen und Zuweisungen](shot:rollen)

## Was jede Berechtigung erlaubt

Fast alle Berechtigungen gelten **für die Veranstaltungen, für die die Rolle zugewiesen ist**: für alle
oder nur für einen Jahrgang. Welche Ansichten in der Seitenleiste erscheinen, hängt davon ab, was du in
der gewählten Veranstaltung darfst.

### Planung

| Berechtigung                                                                   | Ansicht    | Du darfst                                                                                                                                                                                                                                     |
| ------------------------------------------------------------------------------ | ---------- | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| **Ablaufplan ansehen**                                                         | Ablaufplan | alle Tage und Programmpunkte mit Einteilungen sehen, auch Tage im Planungsmodus; den Verlauf der Programmpunkte lesen. Dafür siehst du auch Personen (mit E-Mail), Orte, Gruppen und Fahrzeuge, ohne deren eigene Ansicht, und die Warnungen. |
| **Ablaufplan bearbeiten**                                                      | Ablaufplan | dazu Tage und Programmpunkte anlegen, ändern, löschen, Personen einteilen, Fahrten aufteilen, dabei Fahrzeuge anlegen, den Planungsmodus schalten, Änderungen zurücksetzen und gelöschte Programmpunkte aus dem Papierkorb holen              |
| **Personen ansehen**                                                           | Personen   | die Personen des Jahrgangs mit E-Mail, Gruppen und Anwesenheit sehen                                                                                                                                                                          |
| **Personen bearbeiten**                                                        | Personen   | dazu Personen anlegen, ändern, zusammenführen, löschen und wiederherstellen; E-Mail, „Kann/Will nicht fahren“ und Anwesenheit (auch für mehrere auf einmal) setzen                                                                            |
| **Personen: „Mein Plan“ anderer ansehen**                                      | Personen   | den Plan einer Person so sehen, wie sie ihn selbst sieht, nur zum Lesen; steckt nicht in „bearbeiten“                                                                                                                                         |
| **Gruppen ansehen**                                                            | Gruppen    | Gruppen und ihre Mitglieder sehen; dafür auch die Personen des Jahrgangs mit E-Mail                                                                                                                                                           |
| **Gruppen bearbeiten**                                                         | Gruppen    | dazu Gruppen anlegen, umbenennen, löschen, Mitglieder und „Sichtbar in“ setzen                                                                                                                                                                |
| **Orte ansehen**                                                               | Orte       | Orte mit Karte sehen                                                                                                                                                                                                                          |
| **Orte bearbeiten**                                                            | Orte       | dazu Orte anlegen, ändern, verschachteln, löschen, Adressen suchen, „Sichtbar in“ setzen                                                                                                                                                      |
| **Shuttles: Lagebild und Warnungen ansehen**                                   | Lagebild   | sehen, wer wo ist, Fahrplan, Personen je Ort, Wege, Startorte, Fahrzeuge und Warnungen; dafür auch die Personen des Jahrgangs mit E-Mail                                                                                                      |
| **Shuttles: Startorte setzen, alle Shuttles abhaken, Warnungen stummschalten** | Lagebild   | dazu Startorte setzen und kopieren, **jede** Fahrt abhaken, Mitfahrende ändern, Fahrzeuge anlegen (auch im Programmpunkt), ändern und löschen, Warnungen stummschalten, „Verspätet nach“ einstellen                                           |

### Versand und Daten

| Berechtigung                                     | Ansicht                 | Du darfst                                                                                                                                                                                                       |
| ------------------------------------------------ | ----------------------- | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| **Slack: an Test-Channel senden**                | Slack-Versand           | Nachrichten erstellen und an den Test-Channel schicken, Slack-Konten von Personen wählen und entfernen (auch in der Person), veraltete Pläne sehen. Die erstellten Nachrichten zeigen die Pläne aller Personen. |
| **Slack: echt versenden**                        | Slack-Versand           | dazu Direktnachrichten an die Personen selbst schicken                                                                                                                                                          |
| **Daten importieren**                            | Veranstaltungen & Daten | einen Masterplan in die Veranstaltung importieren                                                                                                                                                               |
| **Daten exportieren**                            | Veranstaltungen & Daten | den Masterplan als Excel-Datei oder in ein Google Sheet exportieren                                                                                                                                             |
| **Veranstaltungen anlegen, bearbeiten, löschen** | Veranstaltungen & Daten | Veranstaltungen ändern und löschen. **Anlegen und kopieren** nur, wenn die Rolle für alle Veranstaltungen gilt.                                                                                                 |

### Verwaltung

| Berechtigung                                               | Ansicht       | Du darfst                                                                                                                                                                                                              |
| ---------------------------------------------------------- | ------------- | ---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| **Getränkeliste: Sorten, Preise und Abrechnung verwalten** | Getränkeliste | Sorten und Preise der [Getränkeliste](getraenkeliste) pflegen, sie schließen und öffnen, sehen, wer wie viele Striche hat, und die Abrechnung kopieren oder herunterladen. Eigene Striche brauchen keine Berechtigung. |
| **Rollen und Zuweisungen verwalten**                       | Rollen        | Rollen zuweisen und entziehen, im eigenen Bereich. Rollen selbst anlegen und ändern nur, wenn die Rolle für alle Veranstaltungen gilt (siehe unten).                                                                   |
| **KI-Assistent: nutzen**                                   | KI-Zugang     | einen [KI-Assistenten](ki-assistenten) verbinden; er arbeitet dann mit deinen übrigen Berechtigungen im Jahrgang. Deine eigenen Aufrufe siehst du im Protokoll                                                         |
| **KI-Assistent: Protokoll ansehen**                        | KI-Zugang     | alle Aufrufe von KI-Assistenten im Jahrgang sehen                                                                                                                                                                      |

### Zusammen nötig

Manche Dinge brauchen zwei Berechtigungen:

| Wofür                                                                           | Berechtigungen                                                     |
| ------------------------------------------------------------------------------- | ------------------------------------------------------------------ |
| [Nachrichten zu Fahrten](fahrt-nachrichten) einschalten, Orga-Channel festlegen | Shuttles: Startorte setzen … **und** Slack: echt versenden         |
| Nachrichten zu Fahrten und Orga-Meldungen von Hand an den Test-Channel          | Shuttles: Startorte setzen … **und** Slack: an Test-Channel senden |

> **E-Mail-Adressen:** Die Personen eines Jahrgangs samt E-Mail sieht nicht nur, wer „Personen ansehen“
> hat, sondern auch, wer Ablaufplan, Gruppen oder Lagebild ansehen darf. Die Ansicht „Personen“ selbst
> erscheint trotzdem nur mit „Personen ansehen“.

### Automatisch enthalten

**Bearbeiten** enthält **ansehen** (Ablaufplan, Personen, Gruppen, Orte, Shuttles), **echt versenden**
enthält **an Test-Channel senden**. Eine Rolle mit „Personen bearbeiten“ braucht also nicht zusätzlich
„Personen ansehen“.

### Ohne Berechtigung

Alle, auch ohne Rolle:

- sehen ihren eigenen Plan in [Mein Plan](mein-plan), über die bei ihnen hinterlegte E-Mail,
- tragen ihre eigene Anwesenheit ein und richten ein Kalender-Abo ein,
- können als **Fahrer\*in oder mitfahrend** ihre eigene Fahrt abhaken, Verspätungen melden, Personen
  hinzufügen und melden, wer fehlt. Ganz aus der Fahrt entfernen
  kann nur das Orga-Team.

**Global Admins** werden beim Betrieb festgelegt und haben immer alle Berechtigungen; das lässt sich in der
App nicht entziehen.

### Als andere Person anmelden {#als-andere-person}

Global Admins können im Seitenpanel einer [Person](personen) **„Als diese Person anmelden“** wählen, etwa um
ein Problem nachzustellen. Oben steht dann durchgehend, als wer sie angemeldet sind, mit **„Beenden“**.

- Es gelten nur die Berechtigungen der anderen Person.
- Gesperrt sind echter Slack-Versand, Rollen, KI-Zugang, Freigaben, Getränkestriche und das Kalender-Abo der
  Person. Fahrten
  lassen sich nicht abhaken, solange das echte Slack-Nachrichten auslöst.
- Läuft die Anmeldung ab oder beendest du sie in einem anderen Tab, ändert die offene Seite nichts mehr und
  bittet ums Neuladen.
- Der Verlauf nennt beide: „Alma Ahorn als Bruno Birke“.
- Andere Global Admins lassen sich nicht auswählen, und die Person muss sich schon einmal angemeldet haben.

Wer nur sehen will, was jemand im Plan hat, nimmt besser „„Mein Plan“ ansehen“.

## Startrollen

Beim ersten Start legt TMK-Bot drei Rollen an, die du danach frei ändern kannst:

| Rolle       | Berechtigungen                                                                       |
| ----------- | ------------------------------------------------------------------------------------ |
| **Planung** | Ablaufplan, Personen, Gruppen und Orte bearbeiten; Daten importieren und exportieren |
| **Versand** | Ablaufplan und Personen ansehen; Slack: echt versenden                               |
| **Lesen**   | Ablaufplan, Personen, Gruppen und Orte ansehen                                       |

Lagebild, Veranstaltungen, Rollen, Getränkeliste, KI-Assistent und „„Mein Plan“ anderer ansehen“ stehen in
keiner Startrolle.

## Zuweisen

Eine Rolle wird einer E-Mail-Adresse zugewiesen, entweder für **alle Veranstaltungen** oder für
**einen Jahrgang** (z. B. MUNBW 2027, gilt dann für VBT, Konferenz und EPL-WE).

Unter **„Rolle zuweisen“** geht das für mehrere auf einmal:

![Eine Rolle einer ganzen Gruppe zuweisen](shot:rolle-zuweisen)

- Gilt die Rolle für einen Jahrgang, stehen dessen Personen mit E-Mail zum Anhaken da, mit Suche und
  einem Klick für **„Alle“** oder eine [Gruppe](gruppen). Wer die Rolle dort schon hat, ist markiert.
  Die Liste siehst du nur mit „Personen ansehen“ im Jahrgang.
- Weitere Adressen (oder bei „Alle Veranstaltungen“ alle) fügst du ins Feld ein, getrennt durch Komma,
  Semikolon oder Zeilenumbruch. Aus dem Mailprogramm kopiert („Max Muster <max@dmun.de>“) zählt nur die
  Adresse.
- Ist eine Adresse ungültig, wird nichts gespeichert und die Meldung nennt sie. Wer die Rolle schon hat,
  wird übersprungen und in der Meldung mitgezählt.

- Rollen **ändern** darf nur, wer „Rollen und Zuweisungen verwalten“ für alle Veranstaltungen hat.
- **Zuweisen** darf auch, wer die Berechtigung nur für einen Jahrgang hat, dann nur dort.
- Niemand kann Berechtigungen vergeben oder entziehen, die man im jeweiligen Bereich nicht selbst hat.

## Beispiele

| Aufgabe                            | passende Berechtigungen                                                                                    |
| ---------------------------------- | ---------------------------------------------------------------------------------------------------------- |
| Programm planen                    | Startrolle **Planung**                                                                                     |
| Tagespläne verschicken             | Startrolle **Versand**                                                                                     |
| Fahrdienst leiten                  | Ablaufplan bearbeiten, Shuttles: Startorte setzen …; für Nachrichten zu Fahrten dazu Slack: echt versenden |
| Am Infotisch Auskunft geben        | Startrolle **Lesen**, ggf. Shuttles: Lagebild und Warnungen ansehen                                        |
| Ein Jahrgang verwaltet sich selbst | alles, für diesen Jahrgang, inkl. Rollen und Zuweisungen verwalten (Rollen zuweisen, aber nicht ändern)    |
