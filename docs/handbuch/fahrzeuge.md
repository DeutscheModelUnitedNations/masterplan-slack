# Fahrzeuge und Fahrten

Ein **Shuttle** ist ein Programmpunkt mit Start und Ziel. Eingeteilt werden Mitfahrende und eine oder
mehrere Personen am Steuer (Lenkrad-Symbol). Der Programmpunkt zählt live mit und markiert, wer zur
gleichen Zeit schon in einem anderen Shuttle sitzt.

![Der Lagebild-Tab „Fahrzeuge“ mit Zeitleiste je Fahrzeug](shot:fahrzeuge)

## Fahrzeuge anlegen

**Fahrzeuge** (Symbol, Name, Sitzplätze, Kennzeichen) gelten je Veranstaltung. Im Lagebild-Tab „Fahrzeuge“
zeigt eine Zeitleiste je Fahrzeug die Fahrten des Tages (rot: überbucht oder doppelt belegt). Dort legt
an, ändert und löscht, wer „Startorte setzen, alle Shuttles abhaken …“ hat. Im Programmpunkt einer
Fahrt wählst du das Fahrzeug; mit derselben Berechtigung legst du dort über **„+ Neues Fahrzeug“**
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

### Mietzeitraum

Unter „Fahrzeuge bearbeiten“ setzt du **„Verfügbar ab“** und **„Verfügbar bis“** (Datum und Uhrzeit,
leer = immer verfügbar). Die Zeitleiste schraffiert die Zeit außerhalb; Fahrten dort sind rot.

## Fahrzeug wählen

Die Auswahl im Programmpunkt zeigt je Fahrzeug, ob es zur gleichen Zeit schon verplant ist und ob es
laut Plan woanders steht als am Start der Fahrt. Ist keins gewählt oder hat das gewählte ein Problem,
steht darunter ein **Vorschlag** (frei, am richtigen Ort, genug Plätze) mit „Übernehmen“. Gesetzt wird
nichts automatisch.

## Fahrt aufteilen

Reicht ein Fahrzeug nicht, teilst du die Fahrt auf: im Programmpunkt **„Auf Fahrzeuge aufteilen“**
(neu: „Anlegen und aufteilen“), dann Fahrzeuge wählen.

- **Am Steuer** schlägt die App vor, wer in der Fahrt schon fährt, sonst wer das Fahrzeug zuletzt
  gefahren hat, sonst jemanden, der fahren kann (nie jemanden mit „Kann/Will nicht fahren“). Ändern: das Lenkrad rechts neben dem Namen antippen.
- **Gruppen bleiben zusammen.** Verteilen: „Gleichmäßig“, „Kleine zuerst“ oder „Große zuerst“.
  Personen lassen sich umsetzen.
- Reichen die Plätze nicht, wird trotzdem aufgeteilt, mit der Warnung „überbucht“.

![Eine Fahrt auf zwei Busse aufteilen: Vorschlag je Fahrzeug, Person am Steuer und Verteilung](shot:fahrt-aufteilen)

Die ursprüngliche Fahrt wird Teil 1, die übrigen sind Kopien („Titel (1/3)“ …). Die Teile fahren
einzeln (Abfahrt, Abhaken, Slack, Verspätung). Beim Speichern eines Teils fragt die App, ob Strecke,
Titel, Uhrzeit und weitere Angaben auch für die anderen gelten. Beim Löschen: „Alle löschen“ oder
„Nur diese“. Slack und „Mein Plan“ erwähnen die anderen Fahrzeuge nicht.

## Warnungen {#warnungen}

- **Überbucht:** mehr Eingeteilte als Plätze (Personen am Steuer mitgezählt, „nicht mitgefahren“
  nicht).
- **Doppelt belegt:** zwei Fahrten zur gleichen Zeit.
- **Nicht verfügbar:** Abfahrt vor bzw. Ankunft nach dem Mietzeitraum.
- **Kann/Will nicht fahren:** am Steuer sitzt jemand mit diesem Schalter an der Person.
- **Leerfahrt fehlt:** Das Fahrzeug steht laut Plan nicht am Start seiner nächsten Fahrt.
  **„Leerfahrt anlegen“** (unter „Lösen“) öffnet einen vorausgefüllten Programmpunkt vom Standort zum Start, Ankunft =
  Abfahrt der nächsten Fahrt, mit passender Person am Steuer, falls jemand dort ist. Angelegt wird erst
  mit „Anlegen“.
