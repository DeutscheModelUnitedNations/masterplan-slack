# Slack-Versand

Hier wird aus dem Masterplan für jede Person ein Tagesplan und als Slack-Direktnachricht verschickt.
Dafür brauchst du „Slack: an Test-Channel senden“; an die Personen selbst nur mit „echt versenden“.

![Die Ansicht „Slack-Versand“](shot:slack-versand)

## Ablauf

1. **Tag wählen** und ggf. **„Nur Änderungen“**.
2. **[Checkliste](#checkliste)** ansehen und beheben, was noch offen ist.
3. **„Nachrichten erstellen“**: Die App ordnet jeder Person ein Slack-Konto zu und baut die Nachricht.
4. **Prüfen**: vor allem „Zuordnung prüfen“.
5. **Ziel wählen** (unten neben dem Senden-Knopf) und senden.

> **Erst testen:** Voreingestellt ist der **Test-Channel**. Erst „Direktnachrichten“ schreibt die
> Personen an, und davor fragt die App mit einer Übersicht nach (Anzahl sicherer, unsicherer,
> schlechter Treffer und leerer Pläne).
>
> Im Test-Channel kommt **eine** Nachricht („🧪 Test: Im echten Betrieb bekämen diese Nachricht 9
> Personen …“), die Pläne stehen als Antworten in ihrem Thread: je Person eine, mit dem Namen, dem
> Slack-Konto, an das sie ginge, und ob es sicher ist. Wer kein Slack-Konto hat, steht auch dort,
> mit „bekäme nichts“.

![Die Rückfrage vor dem echten Versand](shot:slack-bestaetigung)

![Erstellte Nachrichten mit Treffergüte und Filtern](shot:slack-nachrichten)

## Vor dem Versand prüfen {#checkliste}

Unter dem gewählten Tag steht, was dort noch offen ist. **„Ansehen“** führt dorthin, wo du es behebst.
Wichtig (mit Warndreieck) sind:

- **Planungsmodus** oder ein Tag ohne Programmpunkte,
- **wichtige Warnungen** aus dem [Ablaufplan](ablaufplan#warnungen); stummgeschaltete zählen nicht,
- **Fahrten ohne Fahrer\*in**,
- **Personen ohne E-Mail**, die eingeteilt sind und noch kein gespeichertes Slack-Konto haben: Ihr Konto
  sucht die App nur über den Namen.

Nur zum Prüfen sind die übrigen Warnungen und **Personen mit leerem Tag**: Sie sind da, aber nirgends
eingeteilt. Nur der Planungsmodus sperrt den echten Versand, alles andere ist ein Hinweis. Ist noch etwas Wichtiges offen, nennt es auch die Rückfrage vor dem
echten Versand.

![Was am Sitzungstag noch offen ist](shot:slack-checkliste)

## Nachrichten prüfen

Jede Person ist eine Zeile mit Slack-Konto und Treffergüte. Aufgeklappt zeigt sie die Nachricht als
Klartext und das Feld für das Slack-Konto. Ohne Häkchen bekommt die Person keine Nachricht. Filter zeigen,
was Aufmerksamkeit braucht:

- **Zuordnung prüfen**: kein sicherer Slack-Treffer,
- **Leerer Tag**: kein einziger Programmpunkt. Diese Personen werden nicht automatisch entfernt;
  **„Leere Tage ausschließen“** nimmt alle mit einem Klick heraus.
- **Ausgeschlossen**.

Die Liste gilt für den gewählten Tag und Workspace und wird bei einem Wechsel verworfen. **„Neu
erstellen“** für denselben Tag behält deine Häkchen.

## Wie die Slack-Konten gefunden werden {#slack-konten}

1. **Gespeichertes Konto:** Ist bei der Person ein Konto gespeichert, geht die Nachricht immer dorthin; in der Liste
   steht „Gespeichert“. Gespeichert wird es beim Import aus Slack, wenn jemand es hier oder in der [Person](personen) von Hand
   gewählt hat, und nach einem echten Versand an einen sicheren Treffer. **„Entfernen“** hebt das auf;
   ändert sich die E-Mail der Person, endet es von selbst.
2. **E-Mail:** Gibt es ein Slack-Konto mit der E-Mail der Person, geht die Nachricht dorthin. Weicht der
   Slack-Name stark ab, gilt der Treffer als unsicher, weil dann vermutlich die falsche Adresse eingetragen ist.
3. **Name:** Nur ohne Treffer per E-Mail vergleicht die App die Namen. Sie erkennt vertauschte
   Reihenfolge, fehlende Zweitnamen, Umlaute und kleine Tippfehler, und zeigt die Ähnlichkeit:
   - 🟢 **Sicher** (ab 90 %)
   - 🟡 **Unsicher** (75–89 %), bitte prüfen: Es kann eine andere Person sein.
   - 🔴 **Kaum ähnlich** (unter 75 %)

   Heißen mehrere Konten gleich, ist der Treffer immer unsicher.

Unsichere und schlechte Treffer sind **abgewählt**: Sie gehen erst raus, wenn jemand das Konto wählt
oder das Häkchen setzt. Das Konto korrigierst du über das durchsuchbare Feld; haben mehrere Konten
denselben Namen, steht die E-Mail dahinter.

## Nur Änderungen

Die App merkt sich je Person und Tag, welcher Plan zuletzt verschickt wurde. Mit **„Nur Änderungen“**
bekommen nur Personen eine Nachricht, deren Plan sich seitdem geändert hat (Uhrzeit, Titel, Ort, Fahrer\*innen, Verantwortliche, neu, entfällt), z. B. „Uhrzeit: 08:30 statt 08:00“. Wer noch nie etwas bekommen hat,
bekommt den ganzen Plan. Test-Channel und echter Versand zählen getrennt: Ein Test ändert nichts daran,
was die Personen noch bekommen.

## Veraltete Pläne

Ändert sich nach einem echten Versand der Plan einer Person, zeigt die Ansicht oben je Tag, wie viele
Personen einen veralteten Plan haben. **„Änderungen erstellen“** wählt den Tag, „Nur Änderungen“ und
„Direktnachrichten“ und erstellt die Liste; verschickt wird wie immer erst nach Prüfung und Rückfrage.
Tage im Planungsmodus erscheinen hier nicht.

## So sieht die Nachricht aus

Tagespläne kommen von **Agenda (TMK-Bot)**, dem Pinguin: „Hallo Alma, hier ist Agenda 🐧 Das steht für
dich an – Anreise (09.03.2089):“. Danach eine Zeile Überblick („Erster Programmpunkt 07:30 · du fährst eine
Fahrt · 1× verantwortlich“) und ein Block je Programmpunkt:

- Symbol, Uhrzeit (fett) und Titel. Das Symbol ist 🕐 bei Termin und Aufgabe, ℹ️ beim Hinweis und bei Fahrten das des
  [Fahrzeugs](fahrzeuge), etwa 🚌 oder 🚗, ohne Fahrzeug 🚐.
- Darunter 📍 der Ort, 🔑 ob du fährst, 👑 wer verantwortlich ist und bei Team-Info 👥 wer noch dabei ist.

Änderungen beginnen mit 🆕 neu, ✏️ geändert oder ❌ entfällt.

## Workspaces

TMK-Bot kennt drei Slack-Workspaces: **MUNBW**, **MUN-SH** und **DMUN**, jeweils mit eigenem
Test-Channel. Welcher gilt, folgt dem Projekt der Veranstaltung. Oben rechts lässt er sich von Hand
umstellen, bis zum nächsten Wechsel der Veranstaltung. Gespeicherte Slack-Konten gelten je Workspace.
