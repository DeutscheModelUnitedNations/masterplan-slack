# Lagebild

Das Lagebild zeigt, wer wann wo ist und wie die Shuttles laufen. Dafür brauchst du „Shuttles:
Lagebild ansehen“. Es aktualisiert sich bei jeder Änderung sofort (bei getrennter Verbindung einmal
pro Minute).

![Das Lagebild „Jetzt“ mit Bildfahrplan, Orten und nächsten Fahrten](shot:lagebild)

## Wo jemand ist

**Die Shuttles bestimmen den Ort, nicht die Termine.** Jeder Tag beginnt am **Startort** der Person,
sonst dort, wo sie am Vortag aufgehört hat, sonst am Start ihres ersten Shuttles. Danach zählt, was
abgehakt ist:

- **angekommen**: am Ziel,
- **losgefahren**: unterwegs,
- **nicht mitgefahren**: bleibt, wo sie war.

Fahrer\*innen ziehen mit um wie Mitfahrende; Leerfahrten sind ein eigenes Shuttle. Abwesende zählen
nicht mit.

## Filter

Das Suchfeld filtert alle Tabs. Du kannst darin mehrere Personen und Gruppen wählen; sie ergänzen sich.
Bei Personen steht gleich, wo sie sind. Mit einem Fahrzeug bleiben nur seine Fahrten und wer darin sitzt.
Im Tab „Fahrzeuge“ sucht es auch nach Kennzeichen und Ort.
Der Filter steht in der Adresse der Seite: Ein geteilter Link zeigt dasselbe.

## Namen anklicken {#namen}

Namen von Personen und Orten sind Links in den [Ablaufplan](ablaufplan): Er öffnet sich am selben Tag und
zeigt nur, was zu der Person oder dem Ort (samt Unterorten) gehört. Ein Fahrzeug öffnet seine Fahrten im
Fahrplan. „Zurück“ im Browser stellt die vorige Ansicht samt Filter wieder her. Ohne das Recht für die
Zielansicht bleiben die Namen Text.

## Tabs

- **Jetzt:** oben ein Bildfahrplan wie bei der Bahn: jeder Ort eine Linie, so dick wie Personen dort
  sind, jede Fahrt eine Schräge. Ziehen zeigt, wer laut Plan zu einer anderen Uhrzeit wo ist. Darunter
  wer wo ist (mit Unterorten), die Warnungen und die nächsten Fahrten zum Abhaken. Die Abschnitte
  lassen sich einklappen; der Browser merkt sich das.
- **Fahrplan:** alle Fahrten des Tages; was gleichzeitig dieselbe Strecke fährt, steht zusammen.
- **Belegung:** Personen je Ort und Abfahrtszeit, Namen beim Antippen. Tippst du mehrere Zahlen an,
  stehen darunter nur die Personen, die in allen gewählten Zellen sind (z. B. morgens am Bahnhof und
  abends im Landtag).
- **Wege:** der Weg jeder Person (Tagesbeginn → Ziele ihrer Shuttles), zuerst als **Bänder**: die Orte
  des Tages stehen nebeneinander, jedes Band sind Personen mit demselben Weg, je dicker, desto mehr. Mit
  „Liste“ stehen dieselben Wege untereinander.
- **Startorte:** wer den Tag wo beginnt, für mehrere Personen oder ganze Gruppen auf einmal änderbar
  und von einem anderen Tag kopierbar.
- **Fahrzeuge:** siehe [Fahrzeuge](fahrzeuge).

![Der Tab „Fahrplan“](shot:lagebild-fahrplan)

![Der Tab „Belegung“ mit zwei gewählten Zellen](shot:lagebild-belegung)

![Der Tab „Wege“ als Bänder](shot:lagebild-wege)

![Der Tab „Startorte“](shot:lagebild-startorte)

## Warnungen

Die Warnungen sind nach Art zusammengefasst, **Wichtige** zuerst, darunter **„Bitte prüfen“**. Gleiche
Ursache bei mehreren Personen ergibt eine Zeile.

- Termin woanders, als die Shuttles die Person hinbringen (geplant, und live z. B. nach einem
  verpassten Shuttle). Ein Ort, der den anderen enthält, zählt als gleich.
- Shuttle startet woanders, als die Person laut Plan gerade ist.
- Person sitzt in zwei Shuttles zur gleichen Zeit.
- Shuttle X Minuten nach Beginn nicht losgefahren bzw. nach Ende nicht angekommen (X je
  Veranstaltung, Standard 10).
- Fahrzeugwarnungen, siehe [Fahrzeuge](fahrzeuge#warnungen).

Mit „Startorte setzen, alle Shuttles abhaken, Warnungen stummschalten“ kannst du Warnungen einzeln
**stummschalten**. Ändern sich die beteiligten Daten, kommt die Warnung wieder.

## Einstellungen

Unter „Einstellungen“ stehen Verspätungsschwelle, [Nachrichten zu Fahrten](fahrt-nachrichten) und
der Orga-Channel.
