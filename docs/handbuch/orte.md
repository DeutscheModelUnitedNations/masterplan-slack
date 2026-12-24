# Orte

Orte sind Räume, Gebäude und Adressen. Programmpunkte und Fahrten verweisen auf sie.

![Ein Ort mit Karte im Seitenpanel](shot:orte)

## Kartenposition

Ein Ort hat einen Namen und optional eine Position: Adresse suchen oder auf die Karte klicken, auch
nachträglich. Ein gesetzter Pin ist gesperrt; **„Pin versetzen“** gibt ihn für einen Klick frei. Mit Position gibt es

- eine kleine Karte im Programmpunkt und in „Mein Plan“,
- Route und Fahrtzeit für Fahrten,
- Navigationslinks (Google Maps, Apple Karten) in den [Nachrichten zu Fahrten](fahrt-nachrichten).

Die Karten kommen von OpenStreetMap.

## Verschachteln

Orte lassen sich verschachteln, beliebig tief: **Landtag › Plenarsaal**. Angezeigt wird überall der volle
Pfad, auch in Slack. Ohne eigene Position gilt die des übergeordneten Orts. Im Lagebild zählt ein
Ort, der den anderen enthält, als derselbe.

## Sichtbar in {#sichtbar-in}

**„Sichtbar in“** legt fest, wo es den Ort gibt: **nur in dieser Veranstaltung** (Standard), im **ganzen
Jahrgang** oder in **allen Jahrgängen des Projekts** (z. B. alle MUN-SH). Ein Unterort ist nie weiter sichtbar als der Ort, in dem
er liegt.

## Raumplan

**„Raumplan drucken“** im Ort druckt alle Programmpunkte dort und in seinen Unterorten, siehe
[Drucken](drucken).
