# Einstieg

TMK-Bot macht aus dem zentralen **Masterplan** einer Veranstaltung für jede Person einen eigenen
Tagesplan und schickt ihn als Slack-Nachricht. Das Orga-Team pflegt Ablauf, Personen, Orte, Gruppen
und Fahrten an einer Stelle; alle anderen sehen nach dem Login ihren eigenen Plan.

![Der Ablaufplan mit Seitenleiste, Tagen und Programmpunkten](shot:ablaufplan)

## Aufbau der App

Links steht die dunkle **Seitenleiste**: Logo des Projekts, die Auswahl der Veranstaltung und die
Navigation. Welche Einträge dort erscheinen, hängt von deinen [Rollen](rollen) ab.

| Bereich        | Ansicht                                    | Wofür                                            |
| -------------- | ------------------------------------------ | ------------------------------------------------ |
| –              | [Mein Plan](mein-plan)                     | dein eigener Plan, für alle                      |
| –              | [Meine Getränke](getraenkeliste)           | Striche auf der Getränkeliste, für alle          |
| **Planung**    | [Ablaufplan](ablaufplan)                   | Tage und Programmpunkte                          |
|                | [Lagebild](lagebild)                       | Fahrten live: wer ist wo, Fahrplan, Warnungen    |
|                | [Personen](personen)                       | wer dabei ist, E-Mail, Anwesenheit, Slack-Konto  |
|                | [Gruppen](gruppen)                         | viele Personen mit einem Klick einteilen         |
|                | [Orte](orte)                               | Räume und Adressen mit Karte                     |
|                | [Getränkeliste](getraenkeliste)            | Sorten, Preise und Abrechnung                    |
| **Versand**    | [Slack-Versand](slack-versand)             | Tagespläne prüfen und verschicken                |
|                | [Veranstaltungen & Daten](veranstaltungen) | Veranstaltungen anlegen, kopieren, Import/Export |
| **Verwaltung** | [Rollen](rollen)                           | wer was darf                                     |
|                | [KI-Zugang](ki-assistenten)                | KI-Assistenten verbinden                         |

Unten in der Seitenleiste stehen dein Login, der Umschalter für helles und dunkles Design, das
Handbuch und „Abmelden“.

Jede Art von Programmpunkt hat **überall dieselbe Farbe**: Termine blau, Aufgaben gelb, Shuttles grün,
Hinweise grau. Was du selten brauchst, etwa Drucken und den [Papierkorb](papierkorb), steht oben neben
dem Hauptknopf. Reicht der Platz nicht (Handy, offenes Seitenpanel), steht es unter **„Mehr“**.

Auf dem **Handy** bringt dich die Leiste unten mit einem Tipp zu „Mein Plan“ und den Getränken, mit Rolle
auch zu Ablaufplan und Lagebild. Alles andere steht im Menü oben links.

![„Mein Plan“ auf dem Handy mit der Leiste unten](shot:handy)

## Projekte, Jahrgänge, Veranstaltungen

Jede Veranstaltung hat ein **Projekt** (DMUN, MUN-SH, MUNBW), eine **Art** (Konferenz,
VBT/Vorbereitungswochenende, EPL-WE) und ein **Jahr**. Ein eigener Name ist optional, sonst heißt sie
z. B. „MUNBW 2027 VBT“.

- **Projekt + Jahr = Jahrgang.** VBT, Konferenz und EPL-WE eines Jahrgangs teilen sich dieselben
  [Personen](personen). Der Ablaufplan gehört dagegen zu einer einzelnen Veranstaltung.
- Das **Projekt** bestimmt Akzentfarbe (Türkis, Rot, Orange), Logo und den Slack-Workspace.
- In der Seitenleiste wählst du Projekt → Jahrgang → Veranstaltung. Der neueste und der vorherige
  Jahrgang stehen immer da, ältere unter „Ältere“.

## Bearbeiten funktioniert überall gleich

Ein Klick auf eine Zeile öffnet rechts das **Seitenpanel**. Die Liste bleibt daneben sichtbar (auf dem
Handy füllt das Seitenpanel den Bildschirm). **Esc** schließt es. Hast du etwas geändert und nicht
gespeichert, fragt die App nach, auch wenn du die Seite oder Veranstaltung wechselst.

Beim ersten Öffnen einer Ansicht bietet die App einen kurzen **Rundgang** an. „Nein danke“ schaltet das
Angebot in diesem Browser ganz ab; starten kannst du ihn jederzeit über das **„?“** neben dem Titel.

![Ein Schritt des Rundgangs im Ablaufplan](shot:rundgang)

Das **„?“** neben dem Titel jeder Ansicht klappt eine Kurzhilfe auf; „Mehr im Handbuch“ führt auf
die passende Seite hier.

## Suche {#suche}

**„Suchen“** in der Seitenleiste oder **Strg + K** (Mac: ⌘ + K) findet Personen, Gruppen, Orte, Fahrzeuge
und die Programmpunkte **aller Tage** der gewählten Veranstaltung. Mehrere Wörter grenzen ein, z. B.
„spülen samstag“. Pfeiltasten und Enter genügen; ein Treffer öffnet den Eintrag. Darfst du ihn nicht
bearbeiten, zeigt der Ablaufplan, was dazu passt. Die Suche gibt es nur mit einer [Rolle](rollen).

![Die Suche mit Treffern](shot:suche)

## Links teilen

Seite, Veranstaltung, Tag, Ansicht und der geöffnete Eintrag stehen in der Adresse. Du kannst Links
also weitergeben, und Zurück/Vorwärts im Browser funktionieren. Was jemand sieht, entscheiden trotzdem
die eigenen Berechtigungen.

## Live

Steht oben neben dem Titel **„Live“**, erscheinen Änderungen anderer von selbst, ohne Neuladen. Das
gilt für „Mein Plan“, „Meine Getränke“, Ablaufplan, Lagebild und Getränkeliste.
