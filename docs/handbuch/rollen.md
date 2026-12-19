# Rollen und Berechtigungen

Was jemand in TMK-Bot sieht und darf, regeln **Rollen**. Eine Rolle bündelt einzelne Berechtigungen
und wird per E-Mail zugewiesen. Wer keine Rolle hat, sieht nur [Mein Plan](mein-plan).

![Die Ansicht „Rollen“ mit Rollen und Zuweisungen](shot:rollen)

## Berechtigungen

| Bereich         | Berechtigungen                                                                                    |
| --------------- | ------------------------------------------------------------------------------------------------- |
| Veranstaltungen | anlegen, bearbeiten, löschen                                                                      |
| Ablaufplan      | ansehen · bearbeiten                                                                              |
| Personen        | ansehen · bearbeiten                                                                              |
| Gruppen         | ansehen · bearbeiten                                                                              |
| Orte            | ansehen · bearbeiten                                                                              |
| Daten           | importieren · exportieren                                                                         |
| Slack           | an Test-Channel senden · echt versenden                                                           |
| Shuttles        | Lagebild und Warnungen ansehen · Startorte setzen, alle Shuttles abhaken, Warnungen stummschalten |
| Rollen          | Rollen und Zuweisungen verwalten                                                                  |
| KI-Assistent    | nutzen · Protokoll ansehen                                                                        |

Manche schließen andere ein: **bearbeiten** enthält **ansehen**, **echt versenden** enthält **an
Test-Channel senden**.

## Startrollen

Beim ersten Start legt TMK-Bot drei Rollen an, die du danach frei ändern kannst:

- **Planung**: Ablaufplan, Personen, Gruppen, Orte bearbeiten und mehr,
- **Versand**: Ablaufplan und Personen ansehen, echt versenden,
- **Lesen**: Ablaufplan, Personen, Gruppen und Orte ansehen.

## Zuweisen

Eine Rolle wird einer E-Mail-Adresse zugewiesen, entweder für **alle Veranstaltungen** oder für
**einen Jahrgang** (z. B. MUNBW 2027, gilt dann für VBT, Konferenz und EPL-WE).

- Rollen **ändern** darf nur, wer „Rollen verwalten“ für alle Veranstaltungen hat.
- **Zuweisen** darf auch, wer das Recht nur für einen Jahrgang hat, dann nur dort.
- Niemand kann Berechtigungen vergeben oder entziehen, die man im jeweiligen Bereich nicht selbst hat.

**Global Admins** werden beim Betrieb festgelegt und haben immer alle Rechte; das lässt sich in der
App nicht entziehen.

## Ohne Rolle

- Alle sehen ihren eigenen Plan über die bei ihnen hinterlegte E-Mail.
- **Fahrer\*innen und Mitfahrende** brauchen keine Rolle, um ihr Shuttle abzuhaken, Verspätungen zu
  melden und Mitfahrende zu ändern.
