# Fahrzeuge und Fahrten

**Shuttle** ist die Art eines Programmpunkts mit Start und Ziel, jede einzelne heißt **Fahrt**. Eingeteilt
werden Mitfahrende und eine oder mehrere Fahrer\*innen (Lenkrad-Symbol). Der Programmpunkt zählt live mit
und markiert, wer zur gleichen Zeit schon bei einem anderen Programmpunkt eingeteilt ist.

![Der Lagebild-Tab „Fahrzeuge“ mit Zeitleiste je Fahrzeug](shot:fahrzeuge)

## Fahrzeuge anlegen

**Fahrzeuge** (Symbol, Name, Sitzplätze, Kennzeichen) gelten je Veranstaltung. Im Lagebild-Tab „Fahrzeuge“
zeigt eine Zeitleiste je Fahrzeug die Fahrten des Tages (rot: überbucht oder doppelt eingeteilt). Dort legt
an, ändert und löscht, wer „Startorte setzen, alle Shuttles abhaken …“ hat. Im Programmpunkt einer
Fahrt wählst du das Fahrzeug; mit „Ablaufplan bearbeiten“ legst du dort über **„+ Neues Fahrzeug“**
gleich eins an.

Das **Symbol** (Auto, Van, Bus, Transporter, Taxi, Fahrrad, Bahn) steht überall neben dem Fahrzeug, in
Slack als passendes Emoji (🚗 🚐 🚌 🚚 🚕 🚲 🚆).

### Wo steht welches Fahrzeug? {#standorte}

Das Bild über den Zeitleisten zeigt je Fahrzeug eine Linie: waagerecht steht es an einem Ort, schräg fährt
es. Gestrichelt heißt: Hier fehlt eine Leerfahrt. Morgens steht ein Fahrzeug, wo seine letzte Fahrt an
einem früheren Tag endete.

### Suchen {#suchen}

Das Suchfeld findet Fahrzeuge nach Name, Kennzeichen, Person, Gruppe oder Ort. Passende Fahrten sind
hervorgehoben, Fahrzeuge ohne Treffer ausgeblendet.

### Drucken {#drucken}

**„Fahrzeugpläne drucken“** macht ein Blatt je Tag mit allen Fahrzeugen untereinander, auf Wunsch
stattdessen ein Blatt je Fahrzeug.

### Verfügbarkeit

Unter „Fahrzeuge bearbeiten“ setzt du **„Verfügbar ab“** und **„Verfügbar bis“** (Datum und Uhrzeit,
leer = immer verfügbar), z. B. für den Mietzeitraum. Die Zeitleiste schraffiert die Zeit außerhalb; Fahrten dort sind rot.

## Fahrzeug wählen

Die Auswahl im Programmpunkt zeigt je Fahrzeug, ob es zur gleichen Zeit schon verplant ist und ob es
laut Plan woanders steht als am Start der Fahrt. Ist keins gewählt oder hat das gewählte ein Problem,
steht darunter ein **Vorschlag** (frei, am richtigen Ort, genug Plätze) mit „Übernehmen“. Gesetzt wird
nichts automatisch.

## Fahrt aufteilen

Reicht ein Fahrzeug nicht, teilst du die Fahrt auf: im Programmpunkt **„Auf Fahrzeuge aufteilen“**
(neu: „Anlegen und aufteilen“), dann Fahrzeuge wählen.

- **Fahrer\*innen** schlägt die App vor: zuerst, wer in der Fahrt schon fährt, dann, wer das Fahrzeug
  zuletzt gefahren hat, sonst eine andere Person, die fahren kann. Wer „Kann/Will nicht fahren“ gesetzt
  hat, wird nie vorgeschlagen. Zum Ändern tippst du das Lenkrad rechts neben dem Namen an.
- **Gruppen bleiben möglichst zusammen.** Getrennt wird, wenn die Plätze nicht reichen oder jemand ein
  anderes Fahrzeug fährt. Verteilen: „Gleichmäßig“, „Kleine zuerst“ oder „Große zuerst“.
  Personen lassen sich umsetzen.
- Reichen die Plätze nicht, wird trotzdem aufgeteilt, mit der Warnung „überbucht“.

![Eine Fahrt auf zwei Busse aufteilen: Vorschlag je Fahrzeug, Fahrer\*in und Verteilung](shot:fahrt-aufteilen)

So entstehen **Teilfahrten** („Titel (1/3)“ …). Die ursprüngliche Fahrt wird die erste, die übrigen sind
Kopien. Jede Teilfahrt läuft für sich (Abfahrt, Abhaken, Slack, Verspätung). Beim Speichern einer Teilfahrt fragt die App, ob Strecke,
Titel, Uhrzeit („Von“ und „Bis“ um dieselben Minuten) und weitere Angaben auch für die anderen gelten. Beim Löschen: „Alle löschen“ oder
„Nur diese“. Slack und „Mein Plan“ erwähnen die anderen Fahrzeuge nicht.

## Warnungen {#warnungen}

- **Zu wenig Plätze:** mehr Eingeteilte als Plätze (Fahrer\*innen zählen mit, wer fehlt nicht).
- **Fahrzeug doppelt eingeteilt:** zwei Fahrten zur gleichen Zeit.
- **Fahrzeug nicht verfügbar:** Abfahrt vor „Verfügbar ab“ oder Ankunft nach „Verfügbar bis“.
- **Fährt, obwohl die Person nicht fahren kann oder will:** Als Fahrer\*in ist jemand eingeteilt, bei dem
  „Kann/Will nicht fahren“ gesetzt ist.
- **Leerfahrt fehlt:** Das Fahrzeug steht laut Plan nicht am Start seiner nächsten Fahrt.
  **„Leerfahrt anlegen“** (unter „Lösen“) öffnet einen vorausgefüllten Programmpunkt vom Standort zum
  Start. Die Ankunft ist die Abfahrt der nächsten Fahrt. Ist jemand Passendes dort, ist die Person als
  Fahrer\*in eingetragen. Angelegt wird erst mit „Anlegen“.
