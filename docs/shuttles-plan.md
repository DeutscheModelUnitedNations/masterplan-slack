# Shuttles, Lagebild und verschachtelte Orte

> Umgesetzt (Branch `shuttles`, Schritte 1–8). Abweichung vom Plan: Shuttles anlegen bleibt bei
> `schedule.edit` (es sind Programmpunkte); `shuttles.edit` regelt Startorte, Status aller
> Shuttles, Personen entfernen, Stummschalten und die Verspätungsschwelle.

Ziel: Auf Konferenzen sind Teams gleichzeitig an verschiedenen Orten. Die App soll zeigen, wer gerade
wo ist, Shuttles koordinieren (wer ist schon gefahren?) und Orte verschachteln können
(Landtag › Plenarsaal).

## Grundidee

- **Wo eine Person ist, bestimmen ihre Shuttles** – nicht ihre Termine.
- Ein Shuttle ist ein normaler Ablaufplan-Punkt mit zusätzlichem **Startort** (`from_location_id`).
  Zeit, Zuordnung von Personen/Gruppen und Slack-DM gibt es damit geschenkt.
- Ein Shuttle = eine Fahrt (ein Fahrzeug). Mitfahrende sind vorab zugeordnet.

## Datenmodell

| Änderung                                           | Zweck                                                                                                          |
| -------------------------------------------------- | -------------------------------------------------------------------------------------------------------------- |
| `locations.parent_id`                              | Orte beliebig tief verschachteln; keine Zyklen; ein Kind ist nie weiter sichtbar (`scope`) als sein Eltern-Ort |
| `schedule_items.from_location_id`                  | gesetzt ⇒ Punkt ist ein Shuttle (von → nach `location_id`)                                                     |
| `schedule_items.departed_at/_by`, `arrived_at/_by` | Status des ganzen Shuttles, mit wer getippt hat                                                                |
| `schedule_assignments.driver`                      | ein oder mehrere Fahrer:innen pro Shuttle                                                                      |
| `schedule_assignments.missed`                      | „nicht mitgefahren“                                                                                            |
| `person_day_starts` (Person, Tag, Ort)             | Startort pro Person und Tag                                                                                    |
| `muted_warnings` (Veranstaltung, Schlüssel)        | stummgeschaltete Warnungen                                                                                     |
| `events.shuttle_late_minutes` (Standard 10)        | Schwelle für Verspätungswarnungen                                                                              |
| Berechtigungen `shuttles.read` / `shuttles.edit`   | read: Lagebild + Warnungen; edit: Shuttles, Startorte, alles abhaken, Warnungen stummschalten                  |

## Rechte

- `shuttles.edit` (⇒ `shuttles.read`): alles rund um Shuttles für alle Shuttles.
- **Fahrer:innen** (über die exakt gespeicherte E-Mail erkannt, wie „Mein Plan“) dürfen bei _ihren_
  Shuttles: losgefahren / angekommen / nicht mitgefahren setzen und zurücknehmen, und Personen
  **hinzufügen** (nicht entfernen). Dafür sehen sie alle Namen des Jahrgangs – nur Namen, keine E-Mails.
- **Mitfahrende** dürfen ihr Shuttle in „Mein Plan“ als **losgefahren** und **angekommen** markieren (nicht zurücknehmen)
  und sehen dessen Status.

## Wo ist eine Person?

1. Tagesbeginn: Startort des Tages → sonst Endposition des Vortags → sonst Startort des ersten Shuttles.
2. Shuttles des Tages in Zeitreihenfolge: losgefahren ⇒ unterwegs, angekommen ⇒ am Ziel,
   „nicht mitgefahren“ ⇒ bleibt, wo sie war.
3. Fahrer:innen zählen wie Mitfahrende (Leerfahrten werden als Shuttle angelegt).

## Warnungen (nur im Lagebild, Planungswarnungen auch im Ablaufplan-Editor)

- **Ortsabweichung**: Termin ist woanders, als die Shuttles die Person hinbringen (geplant und live).
  Ein Ort, der den anderen enthält oder in ihm liegt, gilt als gleich.
- **Shuttle-Kette**: Startort eines Shuttles passt nicht zur Position der Person.
- **Doppelt**: Person sitzt in zwei Shuttles zur gleichen Zeit – auch direkt beim Zuordnen markiert.
- **Verspätet**: nicht losgefahren X Minuten nach Beginn bzw. nicht angekommen X Minuten nach Ende.
- Keine Warnung für Termine ohne Ort oder Personen ohne Shuttles.
- **Stummschalten** gilt für genau diese Warnung; der Schlüssel enthält die beteiligten Daten, ändern
  die sich, kommt die Warnung zurück. Stumme Warnungen bleiben unter „Stumm“ sichtbar.

## Oberfläche

- Orte als Baum mit vollem Pfad („Campus › Landtag › Plenarsaal“) überall.
- Startorte pro Tag: für ganze Gruppen setzen, je Person anpassen, „von Tag kopieren“.
- Shuttle zuordnen: Live-Zähler („12 Personen · 2 Fahrer“), ⚠ bei Personen in überlappenden Shuttles.
- Abhak-Seite (Handy): Shuttles des Tages, losgefahren / angekommen, nicht mitgefahren, Person hinzufügen.
- Lagebild: Orte als Baum mit Personen, „unterwegs“, „nicht erfasst“, Warnungen; Gruppenfilter;
  aktualisiert alle 20 s.
- Pro Shuttle (im Editor): „In der Slack-Nachricht“ – nur die Zeile · Zeile + Fahrer · Mitfahrende sehen
  Fahrer, Fahrer sehen Mitfahrende · **Fahrer + alle Mitfahrenden für alle** (Standard).

## Bewusst nicht drin

- xlsx-Import/Export von Shuttles und Startorten.
- Mögliche spätere Features: Slack-Benachrichtigung bei Live-Warnungen (an Fahrer:innen oder einen
  Team-Channel); Fahrzeuge, Plätze, Kapazitätsplanung.

## Reihenfolge

1. Orts-Hierarchie
2. Shuttle-Punkte: Startort, Fahrer:innen, Editor, Zähler
3. Startorte pro Tag
4. Shuttle-Status, Abhak-Seite, Rechte für Fahrer:innen und Mitfahrende
5. Lagebild
6. Warnungen inkl. Stummschalten und Verspätungsschwelle
7. Slack-Auswahl „Shuttle-Details“
8. `check:abilities`, Doku
