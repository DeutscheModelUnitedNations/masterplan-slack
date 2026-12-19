# Bedienung

Wie die App aufgebaut ist und was die einzelnen Ansichten können. Einrichtung und Betrieb stehen in
[betrieb.md](betrieb.md), Entwicklung in [entwicklung.md](entwicklung.md).

## Aufbau

Das Orga-Team pflegt den Masterplan in den Ansichten links. Wer keine Rolle hat, sieht beim Login nur
„Mein Plan“: eine schreibgeschützte Ansicht des eigenen Zeitplans, über alle Veranstaltungen, bei
denen die Person dabei war.

**Kalender-Abo:** In „Mein Plan“ erzeugt jede Person einen geheimen Link (`/kalender/<token>.ics`)
für Google, Apple oder Outlook. Kalender-Apps rufen ihn ohne Login ab; deshalb ist er bewusst
sparsam und abgesichert:

- enthält nur Titel, Zeit und Ort des eigenen Plans (ohne Planungstage), keine Namen anderer
- 256 Bit Zufall, gespeichert nur als SHA-256-Hash; der Link wird nur einmal angezeigt
- ein Link je Person: neu erzeugen macht den alten sofort ungültig, „Abo beenden“ ebenso
- ungültig, wenn die Person gelöscht wird oder sich ihre E-Mail ändert (auch wenn sie zurückkommt)
- gilt bis 30 Tage nach dem letzten Tag des Jahrgangs; ungültige Links geben immer dasselbe 404

### Oberfläche & Corporate Design

Aufbau wie der DMUN-Mitgliedshub: links eine dunkle Seitenleiste mit Logo des
Projekts, Veranstaltungsauswahl (aufklappbar) und Navigation (Mein Plan; Planung: Ablaufplan,
Lagebild, Personen, Gruppen, Orte; Versand: Slack-Versand, Veranstaltungen & Daten;
Verwaltung: Rollen), rechts die jeweilige Seite. Farben, Schrift (Outfit) und daisyUI-Themes kommen aus
dem Paket `@deutschemodelunitednations/corporate-identity`.

Jede Veranstaltung hat ein **Projekt** (DMUN, MUN-SH, MUNBW), eine **Art**
(Konferenz, VBT/Vorbereitungswochenende, EPL-WE) und ein **Jahr** – alle drei
sind Pflicht, ein eigener Name ist optional (sonst z.B. „MUNBW 2027 VBT“).
Projekt + Jahr bilden den **Jahrgang**. Das Projekt bestimmt Akzentfarbe
(Türkis, Rot, Orange), Logo und den Slack-Workspace; die Seitenleiste wählt
Projekt → Jahrgang (neuester und vorheriger fest, ältere unter „Ältere“) →
Veranstaltung. Gepflegt wird das unter „Veranstaltungen & Daten“. Projekt oder
Jahr einer Veranstaltung lassen sich nur ändern, solange sie die einzige ihres
Jahrgangs ist – dann zieht der ganze Jahrgang samt Personen und Rollen mit um.

**Personen** gehören zum Jahrgang, nicht zu einer einzelnen Veranstaltung:
VBT, Konferenz und EPL-WE von z.B. MUNBW 2027 teilen sich dieselben Personen
(samt E-Mail). Der Ablaufplan bleibt pro Veranstaltung. E-Mails werden klein
geschrieben gespeichert und verglichen.

**Gruppen und Orte** haben eine Reichweite: nur diese Veranstaltung (Standard),
der ganze Jahrgang oder – nur Orte – alle Jahrgänge des Projekts (z.B. alle MUN-SH). Wird die
Veranstaltung gelöscht, der sie gehören, wandern sie an eine andere, in der sie
sichtbar sind.

**Bearbeitet wird überall gleich:** Ein Klick auf eine Zeile öffnet rechts eine Leiste, die Liste
bleibt daneben sichtbar (auf dem Handy füllt die Leiste den Bildschirm). Esc schließt sie; bei
ungespeicherten Änderungen fragt die App nach, auch beim Wechsel der Seite oder Veranstaltung.

**Links:** Seite, Veranstaltung, Tag, Ansicht und der geöffnete Eintrag stehen in der URL. Links lassen
sich also teilen, und Zurück/Vorwärts funktionieren. Was jemand sieht, entscheiden weiter die Berechtigungen.

## Rollen

- **Global Admin**, wenn die E-Mail in `ADMIN_EMAILS` steht (kommagetrennt).
  Hat immer alle Berechtigungen und lässt sich in der App nicht entziehen.
- **Rollen** bündeln einzelne Berechtigungen (Liste in `src/lib/permissions.ts`,
  z.B. `schedule.edit`, `people.read`, `slack.send_live`, `roles.manage`) und
  werden in der Ansicht „Rollen“ per E-Mail zugewiesen – entweder für **alle
  Veranstaltungen** oder für **einen Jahrgang** (Projekt + Jahr, z.B. MUNBW 2027 –
  gilt dann für VBT, Konferenz und EPL-WE gleichermaßen). `….edit` schließt `….read` ein,
  `slack.send_live` schließt `slack.send_test` ein, `shuttles.edit` schließt
  `shuttles.read` ein. Beim ersten Start werden die
  Startrollen _Planung_, _Versand_ und _Lesen_ angelegt; danach frei editierbar.
- Rollen ändern darf nur, wer `roles.manage` für alle Veranstaltungen hat;
  zuweisen auch, wer es nur für einen Jahrgang hat – und niemand kann Berechtigungen
  vergeben, die er/sie im jeweiligen Geltungsbereich nicht selbst hat.
- **Alle** sehen außerdem ihren eigenen Zeitplan, zugeordnet über ihre
  Login-E-Mail (siehe unten). Wer keine Rolle hat, sieht nur den.
- **Fahrer\*innen und Mitfahrende** brauchen keine Rolle: Wer in einem Shuttle
  eingeteilt ist (über die exakt hinterlegte Login-E-Mail), kann es in „Mein Plan“
  als losgefahren/angekommen abhaken und das zurücknehmen, „nicht mitgefahren“ setzen und Personen
  hinzufügen (sieht dafür alle Namen des Jahrgangs, keine E-Mails).

### Zuordnung Login-E-Mail → Person

Beim Login zählt **nur eine explizit hinterlegte E-Mail**: Jede Person, bei
der genau die Login-E-Mail eingetragen ist, gehört zu diesem Login – über
alle Jahrgänge hinweg. Wer bei mehreren Veranstaltungen (oder Jahrgängen)
dabei war, sieht also alle davon und wählt oben aus, welche angezeigt wird;
neueste zuerst. Geraten wird nicht mehr: ein falscher Treffer würde fremde
Zeitpläne aller Jahrgänge offenlegen. Ohne hinterlegte E-Mail sieht die
Person "kein Zeitplan gefunden", bis jemand mit `people.edit` die Adresse in der
Personenverwaltung einträgt. Das Schema `v.nachname@dmun.de` (erster
Buchstabe des Vornamens + Nachname) dient dort nur noch als Vorschlag, den man
per Klick übernimmt. Der Filter „Ohne E-Mail“ zeigt, wem noch eine Adresse fehlt.

## Funktionen im Detail

### Zuordnung zu Slack

Ist bei einer Person eine E-Mail hinterlegt und gibt es dazu ein Slack-Konto, geht die Nachricht
**immer dorthin** (braucht den Scope `users:read.email`). Weicht der Slack-Name stark ab (< 75 %
Ähnlichkeit), erscheint eine Warnung, weil dann vermutlich die falsche Adresse hinterlegt ist.
Nur ohne Treffer per E-Mail zählt der Name. Gesendet wird an die Slack-ID; haben mehrere Konten
denselben Namen, steht in der Auswahl die E-Mail dahinter.

### Gespeicherte Slack-Konten

Ein Slack-Konto wird an der Person gespeichert, sobald es bestätigt ist: wenn jemand es unter
„Slack-Versand“ von Hand wählt (auch den Vorschlag selbst), oder nach einem echten Versand an einen
sicheren Treffer (über die E-Mail oder sicher über den Namen). Danach geht jeder Versand dorthin, ohne
neu zu raten; in der Liste steht „Gespeichert“. „Lösen“ hebt das auf. Ändert sich die E-Mail der Person,
endet die Bestätigung von selbst. Gespeichert wird je Workspace.

Unter **Personen** zeigt das Panel einer Person, mit welchem Slack-Konto sie im Workspace der
Veranstaltung verbunden ist (für alle mit Test-Versand-Recht). Dort lässt sich ein Konto wählen
(Liste nach Vornamen sortiert) oder lösen. Wer Gruppen bearbeiten darf, setzt dort auch die Gruppen
der Person.

Unsichere und schlechte Treffer sind beim Erstellen der Nachrichten **abgewählt**: Sie gehen erst raus,
wenn jemand das Konto bestätigt oder das Häkchen setzt. Die Nachrichten zu Fahrten richten sich weiter
nur nach der E-Mail.

### Intelligenter Namens-Abgleich (Slack)

Die Zuordnung Personen-Name → Slack-Konto läuft über einen normalisierten,
token-sortierten **Jaro-Winkler-Vergleich** kombiniert mit einer
Token-Überschneidung. Damit werden zuverlässig erkannt: vertauschte
Reihenfolge, fehlende Zweit-/Mittelnamen, Umlaute/Akzente, kleinere
Tippfehler.

Für jede Person zeigt die App die **Ähnlichkeit in Prozent** und eine
farbige Bewertung:

- 🟢 **Sicher** (≥ 90 %)
- 🟡 **Unsicher** (75–89 %) – bitte kurz prüfen
- 🔴 **Kein guter Treffer** (< 75 %)

Das Slack-Konto lässt sich pro Person über ein durchsuchbares Feld
manuell korrigieren.

### Nachrichten prüfen

Jede Person ist eine Zeile mit Slack-Konto und Treffergüte; aufgeklappt zeigt sie die
Nachricht als Klartext und das Feld für das Slack-Konto. Das Häkchen schließt sie vom Versand aus.
Filter zeigen nur, was Aufmerksamkeit braucht: **Zuordnung prüfen**, **Leerer Tag**,
**Ausgeschlossen**. Die Liste gilt für den gewählten Tag und Workspace und wird bei
einem Wechsel verworfen.

### Umgang mit leeren Zeitplänen

Personen ohne einen einzigen Programmpunkt werden mit dem Hinweis
**„Leerer Tag“** markiert, aber nicht automatisch entfernt. Über den
Button **„Leere Tage ausschließen“** lassen sich alle leeren mit einem
Klick vom Versand ausnehmen.

### Planungsmodus pro Tag

Im Ablaufplan lässt sich jeder Tag in den **Planungsmodus** schalten (`schedule.edit`). Dann sieht
ihn nur das Orga-Team (alle mit Rolle für den Ablaufplan), in **„Mein Plan“** fehlt er für alle.
Außerdem gibt es für ihn keinen echten Slack-Versand, keine automatischen Fahrt-Nachrichten und
keine Meldungen an den Orga-Channel; der Test-Channel geht weiter. Ein Import, der den Tag ersetzt, behält den Modus.

### Termine und Hinweise

Ein Programmpunkt ist ein **Termin** (man muss da sein) oder ein **Hinweis** (nur zur Info, z.B.
„Ballkleidung einpacken“). Hinweise lösen keine Warnungen aus, „Jetzt / Als Nächstes“ überspringt
sie, und in der Slack-Nachricht steht ℹ️ davor. Shuttles sind immer Termine. In Excel
kennzeichnet ein **Sternchen vor dem Titel** einen Hinweis, beim Import wie beim Export.

Sind Personen zur gleichen Zeit für zwei Termine eingeteilt, melden Lagebild und Ablaufplan eine
**Doppelbelegung**, eine Meldung pro Paar von Terminen. Gewollte Überschneidungen lassen sich stummschalten.

### Team-Info

Ist bei einem Programmpunkt **Team-Info** eingeschaltet, sehen alle Eingeteilten, wer noch dabei
ist: in der Slack-Nachricht und in „Mein Plan“. Ohne Team-Info liefert der Server dort keine Namen;
nur bei Shuttles steht immer dabei, wer fährt.

### Gleichzeitig bearbeiten

Hat jemand einen Programmpunkt gespeichert, während er bei dir offen war, wird deine Version nicht
einfach darübergeschrieben: Die Leiste zeigt, wer wann was geändert hat. **„Meine Änderungen
trotzdem speichern“** übernimmt nur, was du geändert hast; **„Deren Stand laden“** verwirft deine
Eingaben. Was wann geändert wurde, steht im Verlauf (siehe unten).

### Papierkorb und Verlauf

Gelöschte Programmpunkte, Personen, Orte und Gruppen bleiben 30 Tage im **Papierkorb** (Knopf oben in
Ablaufplan, Personen, Orte und Gruppen). „Wiederherstellen“ holt sie mit ihrer alten ID zurück, samt
Einteilungen, Gruppen-Mitgliedschaften, Tagesstarts und Unterorten – soweit es die verknüpften Dinge
noch gibt. Den Papierkorb sieht, wer die jeweilige Art bearbeiten darf; Personen gelten für den ganzen
Jahrgang.

Unten in jedem Bearbeiten-Fenster steht der **Verlauf**: wer wann was geändert hat (z. B. „Uhrzeit:
09:00 → 09:30“, „Personen: + Alma Ahorn“). Bei Personen steht nur „E-Mail geändert“, nie die Adresse.
Der Verlauf beginnt mit dieser Version; ältere Änderungen sind nicht aufgezeichnet.

Bei Programmpunkten steht unter einer Änderung **„Zurücksetzen“**: Nach einer Rückfrage kommt der Punkt
auf den Stand vor dieser Änderung zurück – samt allen späteren Änderungen, Einteilungen eingeschlossen.
Der Live-Status einer Fahrt (losgefahren, angekommen) bleibt. Das Zurücksetzen steht selbst im Verlauf
und lässt sich genauso zurücknehmen.

### Nur Änderungen versenden

Die App merkt sich pro Person und Tag, welcher Plan zuletzt verschickt wurde. Mit
**„Nur Änderungen“** entstehen nur Nachrichten für Personen,
deren Plan sich seitdem geändert hat (Uhrzeit, Programmpunkt, Ort, Fahrer\*innen, neu,
entfällt), z.B. „Uhrzeit: 08:30 statt 08:00“. Andere Mitfahrende zählen nicht als Änderung.
Wer noch nie etwas bekommen hat, bekommt den ganzen Plan. Test-Channel und echter Versand
haben getrennte Stände: Ein Test ändert nichts daran, was die Personen selbst noch bekommen.

### Aufbau der Tagespläne

Jede Nachricht beginnt mit Agendas Gruß, danach eine Zeile Überblick („Erster Termin 07:30 · 1 Fahrt am
Steuer“) und dann ein Block je Punkt: Uhrzeit fett, Titel, darunter nur, was es gibt – 📍 Ort und bei
Team-Info 👥 wer sonst noch dabei ist. Slack zeigt Tabs nicht als Spalten, deshalb keine Tabelle mehr.

### Absender in Slack

Tagespläne kommen von **Agenda (TMK-Bot)**, dem Pinguin. Nachrichten zu Fahrten, Erinnerungen und
Meldungen an den Orga-Channel bringt **Ping (TMK-Bot)**, die Taube.

Den Kopf jedes Tagesplans spricht Agenda selbst: „Hallo Alma, hier ist Agenda 🐧 Das steht für dich an –
Anreise (09.03.2089):“, bei Änderungen „… An deinem Plan für … hat sich etwas geändert:“. Der Plan
darunter bleibt sachlich. Ping bleibt neutral, seine Nachrichten sind kurz und dringend.

### Veraltete Pläne

Ändert sich nach einem echten Versand etwas am Plan einer Person (Uhrzeit, Ort, neuer oder entfallener
Punkt …), zeigt „Slack-Versand“ oben je Tag, wie viele Personen einen veralteten Plan haben. „Änderungen
erstellen“ wählt den Tag, „Nur Änderungen“ und „Direktnachrichten“ und erstellt die Liste; verschickt
wird wie immer erst nach Prüfung und Rückfrage. Wer noch nie etwas bekommen hat, zählt nicht als
veraltet. Tage im Planungsmodus erscheinen nicht.

### Sicherheitsabfrage vor echtem Versand

Das Ziel steht unten neben dem Senden-Knopf. Voreingestellt ist **„Test-Channel“**; bei
**„Direktnachrichten“** erscheint vor dem Versand eine **Bestätigungsabfrage** mit Übersicht (Anzahl sicherer,
unsicherer, schlechter Treffer und leerer Zeitpläne).

### Mehrere Workspaces

Die App kennt drei Slack-Workspaces: **MUNBW**, **MUN-SH** und **DMUN**, jeweils
mit eigenem Token und Test-Channel. Welcher gilt, folgt dem Projekt der
gewählten Veranstaltung – pro Anfrage, es gibt keinen serverweiten „aktuellen“
Workspace. Unter „Slack-Versand“ lässt er sich oben rechts von Hand umstellen; das gilt bis
zum nächsten Wechsel der Veranstaltung. Die Slack-Funktionen brauchen
`slack.send_test`, echter Versand `slack.send_live` für die Veranstaltung.

### Locations mit Karte

Locations haben einen Namen und optional eine Koordinate (Adresse suchen oder Klick
auf die Karte, auch nachträglich). Ist ein Programmpunkt mit einer Location verknüpft,
sehen sowohl Admins (im Editor) als auch die betroffenen Personen (im
eigenen Zeitplan) eine kleine OpenStreetMap-Karte mit Marker dazu – keine
API-Keys nötig, die Kartenkacheln kommen direkt von OSM.

Orte lassen sich **verschachteln** (Landtag › Plenarsaal, beliebig tief).
Angezeigt wird überall der volle Pfad, auch in der Slack-Nachricht; ohne eigene
Koordinate gilt die des übergeordneten Orts. Ein Unterort ist nie weiter
sichtbar (Reichweite) als der Ort, in dem er liegt. Im Excel-Blatt „Orte“ steht
der übergeordnete Ort in der Spalte „Übergeordnet“.

### Shuttles & Lagebild

Ein **Shuttle** ist ein Programmpunkt mit Startort (Art „Shuttle“ beim
Bearbeiten: Start und Ziel). Eingeteilt werden Mitfahrende und ein oder mehrere
**Fahrer\*innen** (Lenkrad-Symbol); der Editor zählt live mit und markiert
Personen, die zur gleichen Zeit schon in einem anderen Shuttle sitzen.

**Wo jemand ist, bestimmen die Shuttles, nicht die Termine:** Jeder Tag beginnt am
**Startort** der Person (pro Tag, im Lagebild für ganze Gruppen setzbar und von
einem anderen Tag kopierbar), sonst dort, wo sie am Vortag aufgehört hat, sonst
am Start ihres ersten Shuttles. Danach zählt der abgehakte Status: angekommen =
am Ziel, losgefahren = unterwegs, „nicht mitgefahren“ = bleibt, wo sie war.
Fahrer\*innen ziehen mit um wie Mitfahrende (Leerfahrten als eigenes Shuttle).

Das **Lagebild** (`shuttles.read`) aktualisiert sich bei jeder Änderung sofort (bei getrennter Verbindung
einmal pro Minute). Die Personensuche (mehrere auswählbar, zeigt gleich den Ort) und die Gruppe filtern alle
Ansichten und ergänzen sich:

- **Jetzt** – oben ein Bildfahrplan wie bei der Bahn: jeder Ort eine Linie, so dick wie Personen dort sind, jede
  Fahrt eine Schräge. Ziehen zeigt, wer laut Plan zu einer anderen Uhrzeit wo ist. Darunter wer wo ist (mit
  Unterorten), die nächsten Fahrten zum Abhaken und die Warnungen. Andere Tage als heute beginnen im Plan.
  „Wer ist wo“, Fahrten und Warnungen lassen sich einklappen, der Browser merkt sich das.
- **Fahrplan** – alle Fahrten des Tages; was gleichzeitig dieselbe Strecke fährt, steht zusammen.
- **Belegung** – Personen je Ort und Abfahrtszeit, mit Namen beim Antippen.
- **Wege** – der Weg jeder Person (Tagesbeginn → Ziele ihrer Shuttles).
- **Startorte** – wer den Tag wo beginnt, für mehrere Personen auf einmal änderbar.

Auch **Ablaufplan** und **„Mein Plan“** laden Änderungen von selbst nach, solange „Live“ angezeigt wird.
Verspätungsschwelle, Slack-Nachrichten und Orga-Channel stehen unter „Einstellungen“.

Dazu **Warnungen** (gleiche Ursache bei mehreren Personen = eine Zeile):

- Termin woanders, als die Shuttles die Person hinbringen (geplant, und live
  z.B. nach einem verpassten Shuttle). Ein Ort, der den anderen enthält, zählt
  als gleich.
- Shuttle startet woanders, als die Person laut Plan gerade ist.
- Person sitzt in zwei Shuttles zur gleichen Zeit.
- Shuttle X Minuten nach Beginn nicht losgefahren bzw. nach Ende nicht
  angekommen (X pro Veranstaltung, Standard 10).

**Fahrzeuge** (Name, Sitzplätze, Kennzeichen) gelten je Veranstaltung. Der Lagebild-Tab „Fahrzeuge“
zeigt je Fahrzeug die Fahrten des Tages auf einer Zeitleiste (rot: überbucht oder doppelt belegt);
dort legt sie an, ändert und löscht, wer `shuttles.edit` hat. Im Programmpunkt einer Fahrt wählt man
das Fahrzeug oder legt über „+ Neues Fahrzeug“ gleich eins an (auch mit `schedule.edit`); es steht
dann in der Fahrt und in der Slack-Nachricht. Die Fahrzeugauswahl im Programmpunkt zeigt je Fahrzeug, ob es
zur gleichen Zeit schon verplant ist und ob es laut Plan woanders steht als am Start der Fahrt (Ziel
seiner letzten Fahrt davor, auch vom Vortag; Fahrten ohne Uhrzeit zählen nicht). Ist keins gewählt oder hat das
gewählte ein Problem, steht darunter ein **Vorschlag** (frei, nicht woanders, genug Plätze; am Start
vor unbekanntem Standort, dann das kleinste) mit „Übernehmen“; gesetzt wird nichts automatisch.

**Mindestens eine Person**: Ein Programmpunkt lässt sich nur mit mindestens einer eingeteilten Person
speichern (Dialog und Server, auch beim Aufteilen: kein Fahrzeug bleibt leer). Der Ortshinweis („ist laut
Lagebild dann in …“) steht bei allen Personen, nicht erst bei den ausgewählten.

**„Alle an diesem Ort“** (Personenauswahl im Programmpunkt): hakt alle an, die laut Plan zu Beginn
am Ort sind, beim Shuttle am Start. Abwesende bleiben außen vor.

**Fahrt aufteilen**: Im Programmpunkt-Dialog einer Shuttle-Fahrt „Auf Fahrzeuge aufteilen“ (bei einer
neuen Fahrt „Anlegen und aufteilen“, mit ungespeicherten Änderungen „Speichern und aufteilen“), Fahrzeuge
wählen. Vorschlag: je Fahrzeug fährt, wer in der Fahrt schon fährt, sonst wer das Fahrzeug zuletzt
gefahren hat, sonst irgendwer, der fahren kann/will (nie „Kann/Will nicht fahren“); Gruppen bleiben zusammen (je Person die kleinste Gruppe
der Fahrt). Verteilen: „Gleichmäßig“ (nach Anteil belegter Plätze), „Kleine zuerst“ oder „Große
zuerst“. Personen lassen sich umsetzen, Fahrer*innen ändern. Reichen die Plätze nicht, wird trotzdem
aufgeteilt (Warnung „überbucht“). Die ursprüngliche Fahrt wird Teil 1, die übrigen sind Kopien;
Titel „Titel (1/3)“ … Die Teilfahrten fahren einzeln (Abfahrt, Abhaken, Slack, Verspätung) und
teilen nur `split_id`: Der Dialog zeigt „Teil 2 von 3“ mit Links, beim Speichern fragt er, ob
Strecke, Titel, Uhrzeit (um dieselbe Differenz) und weitere Angaben auch für die anderen gelten.
Beim Löschen einer Teilfahrt fragt die App „Alle löschen“ oder „Nur diese“; „Nur diese“ nummeriert neu, bleibt eine übrig, ist sie wieder eine normale Fahrt. Slack und „Mein Plan“
erwähnen die anderen Fahrzeuge nicht.

**Mietzeitraum**: Unter „Fahrzeuge bearbeiten“ (Lagebild → Fahrzeuge) „Verfügbar ab“ und „Verfügbar
bis“ mit Datum und Uhrzeit, gespeichert als Ortszeit `2026-03-09T10:00`; leer = immer verfügbar. Die
Zeitleiste schraffiert die Zeit außerhalb, Fahrten dort sind rot. Planungswarnung „… ist erst ab …
verfügbar“ bzw. „nur bis …“ (Abfahrt vor dem Beginn oder Ankunft nach dem Ende); im Programmpunkt steht
das Fahrzeug als „nicht verfügbar“, der Vorschlag lässt es aus.

**Leerfahrt fehlt** (Planungswarnung): Ein Fahrzeug steht laut Plan, also am Ziel seiner letzten Fahrt
(auch vom Vortag), nicht am Start seiner nächsten. „Leerfahrt anlegen“ (Ablaufplan, Lagebild-Warnungen und
Tab „Fahrzeuge“) öffnet den Dialog „Neuer Programmpunkt“, vorausgefüllt mit einer Fahrt „Leerfahrt“ ohne
Mitfahrende; angelegt wird erst mit „Anlegen“: vom Standort zum Start, Ankunft = Abfahrt der nächsten
Fahrt, Abfahrt = Ankunft minus Fahrtzeit (auf 5 Minuten aufgerundet; ohne Kartenposition 30 Minuten).
Am Steuer: wer die nächste Fahrt fährt, sonst wer die letzte gefahren ist, jeweils nur wenn die Person
laut Plan zur Abfahrt der Leerfahrt dort ist (und fahren kann/will); sonst niemand. Warnungen: **überbucht** (mehr Eingeteilte als Plätze,
Fahrer\*innen mitgezählt, „nicht mitgefahren“ nicht), **doppelt belegt** (zwei Fahrten zur gleichen
Zeit), und am Steuer sitzt jemand mit **„Kann/Will nicht fahren“** (Schalter an der Person).

Warnungen lassen sich einzeln **stummschalten** (`shuttles.edit`); ändern sich die
beteiligten Daten, erscheint die Warnung wieder. Planungswarnungen zeigt auch
der Ablaufplan-Editor. Pro Shuttle legt „Namen in der Slack-Nachricht“ fest, ob die
Nachricht Fahrer\*innen und Mitfahrende nennt (Standard: beide für alle).

#### Slack-Nachrichten zu Fahrten

Im Lagebild einschaltbar (braucht `shuttles.edit` **und** `slack.send_live`, pro
Veranstaltung, Standard: aus; „nur Test-Channel“ schickt je Fahrt eine Nachricht
dorthin). Die Buttons ändern auch im Testbetrieb den echten Masterplan.

- 10 Minuten (einstellbar) vor der Abfahrt bekommen alle Eingeteilten eine
  Direktnachricht mit **Losgefahren**, danach wird daraus **Angekommen**. Beides lässt sich dort auch
  zurücknehmen. Es bleibt
  eine Nachricht pro Fahrt; sie folgt dem Stand im Masterplan, egal wo abgehakt wird.
- **Mitfahrende ändern** meldet, wer fehlt oder zusätzlich dabei ist (nur Personen
  aus dem Masterplan; zuerst die, die laut Lagebild gerade am Startort sind). Dürfen alle
  Eingeteilten und `shuttles.edit`.
- Die Nachricht nennt die Zieladresse; zwei Links starten die Navigation
  in Google Maps oder Apple Karten.
- Je eine Erinnerung an alle, wenn Abfahrt oder Ankunft nach der
  Verspätungsschwelle nicht bestätigt ist (Ankunft nur bei Fahrten mit Endzeit).
- **Verspätung melden** (auch im Lagebild und in „Mein Plan“) dürfen alle auf der Fahrt.
  Die Minuten gelten gegenüber dem Plan; Warnungen und Erinnerungen verschieben sich mit.
  Ändert sich die geplante Uhrzeit, verfällt die Meldung.
- **Orga-Channel** (Channel-ID im Lagebild, Bot muss Mitglied sein): meldet einmalig
  überfällige und verspätete Fahrten, Fehlende und Personen, die bis 30 Minuten vor einem
  Punkt am falschen Ort sind. Stummgeschaltete Warnungen nicht. Im Testmodus geht alles in
  den Test-Channel; „Meldungen testen“ schickt alle offenen Meldungen des gewählten Tages.
- Im Modus „nur Test-Channel“ lassen sich die Nachrichten an jeder Fahrt auch **von
  Hand auslösen** (`shuttles.edit` und `slack.send_test`), unabhängig von der
  Uhrzeit. Erneutes Senden ersetzt die vorige Testnachricht.
- Zugeordnet wird **nur über die E-Mail**. Wer so nicht gefunden wird, bekommt
  nichts und steht im Lagebild unter „Nicht per Slack erreichbar“.
- Fahrten ohne Uhrzeit und Tage ohne Datum lösen nichts aus.

### Anwesenheit

Jede Person kann beliebig viele Zeiträume haben, in denen sie da ist (von Datum/Uhrzeit bis
Datum/Uhrzeit, ohne Uhrzeit zählt der ganze Tag). Ohne Eintrag gilt sie als immer da. Pflegen kann
das, wer `people.edit` hat (im Seitenpanel der Person oder unter „Anwesenheit festlegen“ für mehrere
auf einmal), und jede Person selbst in „Mein Plan“. Die Anwesenheit gilt je Veranstaltung, VBT und
Konferenz eines Jahrgangs lassen sich also unterschiedlich eintragen; „Mein Plan“ und die
Personenverwaltung bearbeiten die gerade gewählte. Die Excel-Spalte gehört zur exportierten bzw.
importierten Veranstaltung. Punkte an Tagen ohne Datum werden nicht geprüft.

- **Ablaufplan:** Beim Einteilen sind Abwesende ausgegraut (lassen sich aber trotzdem anhaken), wer
  nur einen Teil der Zeit da ist, bekommt ein Uhr-Symbol. „Alle“ und Gruppen haken nur an, wer
  nicht die ganze Zeit fehlt. In der Liste heißt das „Alle Anwesenden“ bzw. der Gruppenname.
- **Übersicht:** Personen → „Anwesenheit“ zeigt je Person und Tag eine Zeitleiste (0–24 Uhr), darüber
  je Tag die Zahl der Anwesenden pro Stunde. Klick auf einen Namen öffnet die Person.
- **Warnung** (Planung), wenn jemand eingeteilt ist, aber ganz oder teilweise fehlt.
- **Lagebild:** Abwesende zählen nicht mit, weder live noch beim Ziehen durch den Tag.
- **Slack** „Mitfahrende ändern“: Abwesende stehen in einer eigenen Gruppe „Abwesend“ ganz unten.
- **Excel:** Spalte „Anwesenheit“ im Blatt „Personen“, z.B. `2026-03-13 14:00 bis 2026-03-15; 2026-03-17`.
  Beim Import bleibt schon Eingetragenes stehen.

### Gruppen

Gruppen sind nur ein Zuordnungs-Werkzeug: eine benannte Menge von Personen,
die sich beim Bearbeiten eines Programmpunkts mit einem Klick komplett
hinzufügen lässt, statt jede Person einzeln anzuhaken. Einzelne Personen
lassen sich danach trotzdem noch abwählen.

### Veranstaltung kopieren

In „Veranstaltungen & Daten“ legt **„Kopieren“** eine neue Veranstaltung mit dem Plan einer bestehenden
an, z. B. die Konferenz des Vorjahres als Vorlage. Kopiert werden Tage, Programmpunkte, Fahrzeuge,
Orte und Gruppen; Orte und Gruppen, die die neue Veranstaltung über ihre Reichweite schon sieht,
werden weiterbenutzt statt verdoppelt. Mit **„Erster Tag“** verschieben sich alle Tage und
Mietzeiten um denselben Abstand (Vorschlag: 52 Wochen später, also derselbe Wochentag). Was unterwegs
geschah (losgefahren, Verspätung, nachträglich Mitfahrende), kommt nicht mit.

**„Personen mitkopieren“** ist aus, solange man es nicht einschaltet:

- Gleicher Jahrgang: Die Personen sind dieselben; Einteilungen, Gruppen-Mitgliedschaften und
  Tagesstarts werden übernommen.
- Neuer Jahrgang: Nur die Namen werden kopiert – ohne E-Mail, Anwesenheit und Slack-Konto, denn die
  gehören zu einem Jahr. Einteilungen, Gruppen und Tagesstarts kommen mit.

### Drucken

Druckansichten öffnen sich in einem neuen Tab; „Drucken“ ruft den Druckdialog des Browsers auf, dort
gibt es auch „Als PDF speichern“. Jedes Blatt kommt auf eine eigene Seite.

- **Raumpläne** (Orte): je Ort alle Programmpunkte dort und in seinen Unterorten, mit Personenzahl,
  dazu Abfahrten und Ankünfte von Shuttles. Einzeln über „Raumplan drucken“ im Ort.
- **Pläne** (Personen): je Person ihr Plan mit Ort und „Am Steuer“, ohne Tage im Planungsmodus. Einzeln
  über „Plan drucken“ in der Person.
- **Fahrzeugpläne** (Lagebild › Fahrzeuge): je Fahrzeug seine Fahrten mit Strecke, Fahrer*innen und
  Mitfahrenden.

Über der Vorschau lassen sich einzelne Tage abwählen, etwa nur der Konferenzsamstag. Oben rechts auf
jedem Blatt steht Agenda. Gedruckt wird, was man in der App lesen darf.

### Tage mit Datum

Tage werden als Tabs angezeigt und können optional ein Datum haben. Ist
ein Tag heute, wird er markiert und beim Öffnen vorausgewählt.

Der Ablaufplan hat zwei Ansichten: die **Liste** (Standard, mit Suche nach Punkt, Ort oder
Person) und den **Kalender** (zeigt Überschneidungen; Klick auf eine freie Zeit legt dort einen
Punkt an). Beide zeigen heute eine Linie mit der aktuellen Uhrzeit, heben laufende Punkte
hervor und grauen vergangene aus. „Mein Plan“ nennt oben, was gerade läuft und was als
Nächstes kommt.
Die Suche gilt in beiden Ansichten. Aus den Vorschlägen lassen sich mehrere Personen auswählen, dann bleiben die Punkte, bei
denen mindestens eine davon eingeteilt ist.

## KI-Assistenten

Ein KI-Assistent (Claude, ChatGPT, Claude Code …) kann mit dem Masterplan arbeiten. Er handelt mit
den Rechten der Person, die ihn verbunden hat – nicht mehr. Wie die Anbindung technisch funktioniert,
steht in [entwicklung.md](entwicklung.md#ki-assistenten-mcp).

- **Berechtigungen:** „KI-Assistent: nutzen“ (`ai.use`) schaltet den Zugang für einen Jahrgang frei,
  „Protokoll ansehen“ (`ai.log`) das Protokoll aller Aufrufe dort. Beide folgen aus keinem anderen
  Recht und stehen in keiner Startrolle. `ai.use` allein zeigt noch keine Daten: was der Assistent
  sieht und ändert, regeln die übrigen Rechte.
- **Nur im Jahrgang:** Jeder Aufruf nennt eine Veranstaltung und läuft mit Rechten nur für deren
  Jahrgang, auch für Global Admins.
- **Personendaten:** Namen kommen gekürzt („Anna Maria M.“), E-Mails, Slack-IDs und „wer hat
  geändert“ gar nicht. Personen anlegen, umbenennen oder zusammenführen, Rollen, Import und
  Veranstaltungen bleiben in der App.
- **Freigabe in TMK-Bot:** Was Teilnehmende erreicht – einen Tag aus dem Planungsmodus holen,
  Shuttle-Nachrichten auf „live“, echter Versand – kann der Assistent nicht selbst auslösen. Er gibt
  dir einen Link auf eine Freigabe-Seite in TMK-Bot (`/freigabe/…`); dort steht, was passiert und bei
  Slack-Versand an wen, und erst dein Klick auf „Freigeben“ führt es aus. Ein „Ja“ im Chat reicht
  nicht. Die Seite sehen nur du selbst, sie gilt 24 Stunden und lässt sich nur einmal entscheiden.
  Echt verschickt wird nur an Personen mit sicherem Slack-Treffer.
- **Ansicht „KI-Zugang“:** Adresse und Anleitung zum Verbinden, die eigenen Verbindungen (Trennen
  wirkt sofort) und das Protokoll des Jahrgangs (eigene Aufrufe mit `ai.use`, alle mit `ai.log`).

## Import & Export (Excel / Google Sheets)

Bestehende Masterpläne lassen sich übernehmen, statt sie abzutippen – im
gleichen Format wie die bisherigen Google Sheets:

- **ein Blatt pro Tag**, zuerst Kopfspalten (`Uhrzeit`, `Bis`,
  `Programmpunkt`, `Ort`, `Team Info`, optional `Datum`, `Zeit-Hinweis` und `Tagesname`), danach
  **eine Spalte pro Person** mit `1` (oder `x`) für "nimmt teil". Spalten wie
  `Summe`, `Mapping` oder `Gruppe` zählen nicht als Person.
- **Fahrten** haben zusätzlich einen `Startort` (`Ort` ist das Ziel), Fahrer\*innen stehen als `F`
  statt `1`. Optional `Fahrt-Details` (`line`, `driver`, `roles`, `all`).
- gleichnamige Orte mit Pfad: `Landtag › Plenarsaal`.
- eine Spalte `Mapping`/`Gruppe` im Tagesblatt wie im alten Tool: dort
  eingetragene Gruppen (`Vorstand;Presse`) oder `Alle` werden der Zeile
  zugeordnet.
- optional ein Blatt **Gruppen/Mapping** (Spalte A Gruppe, B Personen mit
  `;` getrennt), **Personen** (Name, E-Mail, optional Anwesenheit) und **Orte** (Name, Lat, Lng).

Quelle ist entweder eine hochgeladene `.xlsx` (in Google Sheets: Datei →
Herunterladen → Microsoft Excel) oder direkt der Link zu einem Sheet, das
per "Jeder mit dem Link" freigegeben ist. Sind `GOOGLEAUTH_EMAIL` und
`GOOGLEAUTH_SECRET` (Service-Account, wie im alten Tool) gesetzt, reicht es
stattdessen, das Sheet für diese Adresse freizugeben – der Import-Dialog
zeigt sie an. Ohne die beiden Variablen bleibt es bei der Link-Freigabe. Vor dem Speichern zeigt der
Dialog pro Blatt die erkannten Spalten und eine Vorschau; beides lässt sich
anpassen. Personen, Orte und Gruppen werden über den Namen zugeordnet und
fehlende angelegt. E-Mails werden nur übernommen, nie geraten; gehört eine Adresse schon jemand
anderem, bricht der Import mit einer Meldung ab. Ein erneuter Import ersetzt die Programmpunkte
gleichnamiger Tage; Planungsmodus, Startorte der Personen und der Stand für „Nur Änderungen“
bleiben. Gingen dabei Fahrten oder deren Status verloren, fragt der Dialog vorher nach.

Uhrzeiten werden als echte Zeiten gespeichert: `9:00`, `09:00` und `15,45`
werden erkannt, `-` oder leer heißt „keine Uhrzeit“, anderer Text (z.B.
„danach“, „open end“) landet im **Zeit-Hinweis**, der neben oder statt der
Uhrzeit angezeigt wird.

Der Export schreibt eine `.xlsx` in genau diesem Format – sie lässt sich
also z.B. als Vorlage für eine neue Veranstaltung wieder importieren
(Export → Import → Export ergibt dieselbe Datei).

Mit dem Service-Account geht der Export auch **direkt in ein vorhandenes Google Sheet**: das Sheet
für `GOOGLEAUTH_EMAIL` mit Bearbeitungszugriff freigeben und den Link einfügen. Nach einer Rückfrage wird
der **ganze Inhalt ersetzt**. Im Google-Cloud-Projekt des Service-Accounts muss dafür die
_Google Drive API_ eingeschaltet sein.

**Bewusst so:** Es gibt nur einen Service-Account für alle Projekte. Wer `data.import` bzw.
`data.export` für irgendeine Veranstaltung hat, kann jedes Sheet lesen bzw. überschreiben, das für
diese Adresse freigegeben ist – auch eines anderen Projekts oder Jahrgangs. Dafür muss man allerdings
den Link (die nicht erratbare ID) des Sheets kennen. Beide Rechte deshalb nur an vertrauenswürdige
Leute vergeben, Sheets nur so lange wie nötig freigeben und Links nicht herumreichen.

## Hinweise & Grenzen

- **Erst testen:** Vor dem ersten echten Versand einmal mit aktivem
  Test-Channel durchlaufen.
- **Treffer immer kontrollieren:** Besonders gelbe und rote Bewertungen vor
  dem Versand prüfen.
- **E-Mails hinterlegen:** Nur Personen mit hinterlegter E-Mail sehen ihren
  Zeitplan. Beim Import oder Anlegen also die Adressen gleich mitpflegen.
