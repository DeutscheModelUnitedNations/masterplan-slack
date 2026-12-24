# Personen

Personen gehören zum **Jahrgang**: VBT, Konferenz und EPL-WE eines Jahres teilen sich dieselben
Personen. Ansehen kann, wer „Personen ansehen“ hat, ändern mit „bearbeiten“.

![Die Personenliste](shot:personen)

Die Liste zeigt je Person E-Mail, Gruppen, Anwesenheit, das gespeicherte Slack-Konto und ob sie nicht
fahren kann oder will. Mit „Ablaufplan ansehen“ steht dort auch, in wie vielen Programmpunkten der
Veranstaltung sie eingeteilt ist. Auf schmalen Bildschirmen bleiben Name und Gruppen.
Ein Klick auf einen Spaltenkopf **sortiert** danach, noch einer dreht die Reihenfolge um; leere Felder
stehen immer unten.

## E-Mail

Die E-Mail ist das Wichtigste an einer Person:

- Nur wer eine E-Mail hat, sieht nach dem Login [den eigenen Plan](mein-plan).
- In Slack wird die Person darüber **sicher** gefunden, wenn bei ihr noch kein Slack-Konto gespeichert ist.

Die App schlägt eine Adresse nach dem Schema `v.nachname@dmun.de` vor, die du per Klick übernimmst;
eingetragen wird nichts von selbst. Der Filter **„Ohne E-Mail“** zeigt, wem noch eine Adresse fehlt.
Gespeichert wird in Kleinbuchstaben.

## Aus Slack importieren {#slack-import}

**„Aus Slack“** (oben, bei wenig Platz unter „Mehr“) holt alle Mitglieder eines Channels als Personen in
den Jahrgang. Dafür brauchst du
„Personen bearbeiten“ und „Slack: an Test-Channel senden“; der Workspace folgt dem Projekt der
Veranstaltung. Private Channels erscheinen nur, wenn der Bot darin ist.

![Die Vorschau des Imports: neu, schon da, übersprungen](shot:slack-import)

Nach der Wahl des Channels zeigt eine Vorschau, was passiert:

- **Neu:** bekommt eine Person mit dem Namen aus Slack. Die E-Mail wird auf **@dmun.de** umgestellt,
  der Teil vor dem @ bleibt („max.muster@gmail.com“ wird „max.muster@dmun.de“). Das Slack-Konto ist
  gleich gespeichert.
- **Schon da:** gleiches Slack-Konto, gleiche E-Mail oder gleicher Name im Jahrgang. Name und E-Mail
  bleiben, gespeichert wird höchstens das Slack-Konto. Passt nur der Name oder nur die auf @dmun.de
  umgestellte Adresse, steht dort „Unsicher“ mit Name und Adresse aus Slack, und die Person ist nicht
  vorausgewählt.
- **Übersprungen:** Bots, deaktivierte Konten und Konten aus anderen Workspaces.

Einzelne lassen sich abwählen. Mit „Gruppen bearbeiten“ kommen alle Gewählten auf Wunsch auch in eine
Gruppe, auch wer schon da war.

## Eine Person bearbeiten

![Eine Person im Seitenpanel: E-Mail, Gruppen, Slack-Konto, Anwesenheit](shot:person)

Im Seitenpanel stehen außerdem:

- **Gruppen** der Person (mit „Gruppen bearbeiten“),
- das **Slack-Konto** im Workspace der Veranstaltung, siehe
  [Slack-Versand](slack-versand#slack-konten). Im Feld „Konto wählen“ suchst du es aus, „Entfernen“ hebt
  die Zuordnung auf,
- der Schalter **„Kann/Will nicht fahren“** für Fahrten,
- **„„Mein Plan“ ansehen“** (mit „„Mein Plan“ anderer ansehen“): zeigt den Plan so, wie die Person ihn
  sieht. Dort kannst du nur lesen, also keine Fahrten abhaken und keine Anwesenheit ändern; das
  Kalender-Abo der Person siehst du nicht,
- **„Plan drucken“**, siehe [Drucken](drucken),
- der **Verlauf**. Bei E-Mail-Änderungen steht dort nur „E-Mail geändert“, nie die Adresse.

## Doppelte Personen zusammenführen {#zusammenfuehren}

Steht jemand zweimal in der Liste, etwa nach einem Tippfehler im Import, führst du beide zusammen. Dafür
brauchst du „Personen bearbeiten“.

1. Öffne die Person, die **wegfallen** soll.
2. Klappe unten **„Doppelt angelegt? Zusammenführen“** auf und wähle die Person, die bleibt. Ähnliche
   Namen stehen oben.
3. Klicke auf **„Zusammenführen“** und bestätige die Rückfrage.

Einteilungen, Gruppen, Startorte und Getränkestriche gehen über. E-Mail, Slack-Konto und Anwesenheit nur,
wo sie bei der verbleibenden Person fehlen. Die andere Person wird gelöscht und
liegt 30 Tage im [Papierkorb](papierkorb). Holst du sie zurück, bleibt das Übertragene trotzdem auch bei der
verbliebenen Person.

## Anwesenheit {#anwesenheit}

Jede Person kann beliebig viele Zeiträume haben, in denen sie da ist (von Datum/Uhrzeit bis
Datum/Uhrzeit, ohne Uhrzeit zählt der ganze Tag). **Ohne Eintrag gilt sie als immer anwesend.** Pflegen kann
das, wer Personen bearbeiten darf: im Seitenpanel oder oben mit **„Anwesenheit festlegen“** für mehrere auf
einmal. Außerdem trägt jede Person ihre eigene in „Mein Plan“ ein.

Die Anwesenheit gilt **je Veranstaltung**: VBT und Konferenz lassen sich unterschiedlich eintragen.

![Die Anwesenheitsübersicht](shot:anwesenheit)

Der Tab **„Anwesenheit“** zeigt je Person und Tag eine Zeitleiste (0–24 Uhr), darüber je Tag die Zahl
der Anwesenden pro Stunde. Ein Klick auf einen Namen öffnet die Person. Wer fehlt:

- ist im Ablaufplan beim Einteilen ausgegraut,
- löst eine Warnung aus, wenn die Person trotzdem eingeteilt ist,
- zählt im Lagebild nicht mit,
- steht in Slack bei „Mitfahrende ändern“ unter „Abwesend“.

## Aufgaben {#aufgaben}

Der Tab **„Aufgaben“** zeigt, wer wie oft für [Aufgaben](ablaufplan#aufgaben) wie Spülen oder Kochen
eingeteilt ist, am seltensten Eingeteilte zuerst oben. Über „Name“ und „Anzahl“ sortierst du um. Ein Klick auf eine Aufgabe öffnet sie im Ablaufplan.
Sichtbar ist er für alle, die auch den Ablaufplan ansehen dürfen.

![Wer war wie oft dran](shot:aufgaben)
