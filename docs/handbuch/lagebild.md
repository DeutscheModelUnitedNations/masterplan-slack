# Lagebild

Das Lagebild zeigt, wer wann wo ist und wie die Fahrten laufen. Dafür brauchst du „Shuttles:
Lagebild und Warnungen ansehen“. Es aktualisiert sich bei jeder Änderung sofort (bei getrennter Verbindung einmal
pro Minute).

![Das Lagebild „Jetzt“ mit Bildfahrplan, Orten und nächsten Fahrten](shot:lagebild)

## Wo jemand ist

**Die Fahrten bestimmen den Ort, nicht die übrigen Programmpunkte.** Jeder Tag beginnt am **Startort** der Person,
sonst dort, wo sie am Vortag aufgehört hat, sonst am Start ihrer ersten Fahrt. Danach zählt, was
abgehakt ist:

- **angekommen**: am Ziel,
- **losgefahren**: unterwegs,
- **fehlt**: bleibt, wo sie war.

Fahrer\*innen ziehen mit um wie Mitfahrende; Leerfahrten sind eine eigene Fahrt. Abwesende zählen
nicht mit.

## Filter

Das Suchfeld filtert alle Tabs. Du kannst darin mehrere Personen und Gruppen wählen; sie ergänzen sich.
Bei Personen steht gleich, wo sie sind. Mit einem Fahrzeug bleiben nur seine Fahrten und wer darin sitzt.
Im Tab „Fahrzeuge“ sucht es auch nach Kennzeichen und Ort.
Der Filter steht in der Adresse der Seite: Ein geteilter Link zeigt dasselbe.

## Namen anklicken {#namen}

Namen von Personen und Orten sind Links in den [Ablaufplan](ablaufplan): Er öffnet sich am selben Tag und
zeigt nur, was zu der Person oder dem Ort (samt Unterorten) gehört. Ein Fahrzeug öffnet seine Fahrten im
Fahrplan. „Zurück“ im Browser stellt die vorige Ansicht samt Filter wieder her. Ohne die Berechtigung für die Zielansicht bleiben die Namen Text.

## Tabs

- **Jetzt:** oben ein Bildfahrplan wie bei der Bahn. Jeder Ort ist eine Linie, je mehr Personen dort
  sind, desto dicker. Jede Fahrt ist eine Schräge. Ziehst du darin, siehst du, wer laut Plan zu einer
  anderen Uhrzeit wo ist. Darunter steht, wer wo ist (mit Unterorten), dann die Warnungen und die
  nächsten Fahrten zum Abhaken. Die Abschnitte
  lassen sich einklappen; der Browser merkt sich das.
- **Fahrplan:** alle Fahrten des Tages; was gleichzeitig dieselbe Strecke fährt, steht zusammen.
- **Personen je Ort:** wie viele Personen nach jeder Abfahrt wo sind, Namen beim Antippen. Tippst du
  mehrere Zahlen an, stehen darunter nur die Personen, die in allen gewählten Feldern sind (z. B. morgens am Bahnhof und
  abends im Landtag).
- **Wege:** der Weg jeder Person (Tagesbeginn → Ziele ihrer Fahrten), zuerst als **Bänder**. Die Orte des
  Tages stehen nebeneinander. Jedes Band sind Personen mit demselben Weg, je dicker, desto mehr. Mit
  „Liste“ stehen dieselben Wege untereinander.
- **Startorte:** wer den Tag wo beginnt, für mehrere Personen oder ganze Gruppen auf einmal änderbar
  und von einem anderen Tag kopierbar.
- **Fahrzeuge:** siehe [Fahrzeuge](fahrzeuge).

![Der Tab „Fahrplan“](shot:lagebild-fahrplan)

![Der Tab „Personen je Ort“ mit zwei gewählten Feldern](shot:lagebild-belegung)

![Der Tab „Wege“ als Bänder](shot:lagebild-wege)

![Der Tab „Startorte“](shot:lagebild-startorte)

## Warnungen

Die Warnungen sind nach Art zusammengefasst, **Wichtige** zuerst, darunter **„Bitte prüfen“**. Gleiche
Ursache bei mehreren Personen ergibt eine Zeile.

- **Programmpunkt an einem anderen Ort:** woanders, als die Fahrten die Person hinbringen. Passiert das live, z. B. nach
  einer verpassten Fahrt, heißt es **Jetzt am falschen Ort**. Ein Ort, der den anderen enthält, zählt als gleich.
- **Fahrt startet woanders**, als die Person laut Plan gerade ist.
- **Zur gleichen Zeit in zwei Fahrten:** Eine Person ist in beiden eingeteilt.
- **Fahrten nicht abgehakt:** zu lange nach der Abfahrtszeit nicht losgefahren oder nach der Ankunftszeit nicht angekommen.
  Wie viele Minuten zu lange sind, steht unter „Verspätet nach“ (je Veranstaltung, Standard 10).
- Fahrzeugwarnungen, siehe [Fahrzeuge](fahrzeuge#warnungen).

Mit „Startorte setzen, alle Shuttles abhaken, Warnungen stummschalten“ kannst du Warnungen einzeln
**stummschalten**. Ändern sich die beteiligten Daten, kommt die Warnung wieder.

## Einstellungen

Unter „Einstellungen“ stehen „Verspätet nach“, [Nachrichten zu Fahrten](fahrt-nachrichten) und
der Orga-Channel.
