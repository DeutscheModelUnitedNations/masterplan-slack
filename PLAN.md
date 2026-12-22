# Plan: Anpassungen am Masterplan (diktiert am 22.12.2026)

33 diktierte Punkte und 6 Ergänzungen (mit „Neu:“ markiert), sortiert in 9 Pakete. Kein Termindruck (nächster Einsatz in mehr als drei Monaten).
Reihenfolge: zuerst SvelteKit 3 und GUARD-Login aus Paket 7 (Auth.js unterstützt SvelteKit 3 nicht,
beides geht nur zusammen), dann 1, 2, 4, 3, 5, 6, der Rest von 7, zuletzt 8 und 9 (Paket 4 vor 3, weil
der Filter in der URL auch für „Nebeneinander“ gebraucht wird). Jedes Paket ist für sich committbar
(alles auf dem Branch `masterplan-anpassungen` von `rumble`, lokal, kein Push). „Vorschlag“ heißt: so wird es gebaut, wenn niemand widerspricht.

Bei jedem sichtbaren Paket gehören dazu: Handbuchseite in `docs/handbuch/`, betroffene Screenshots
neu (`bun run docs:screenshots <id>`), `bun run check:all`, geschlechtsneutrale Texte.

Neue UI-Komponenten immer mit dem Skill `frontend-design:frontend-design` bauen (vor dem ersten Code laden).

## Entscheidungen (22.12.2026)

1. **Kalenderfarben:** Umschalter „Farbe nach Art / Ort / Gruppe“, Standard Art. Sättigung = wie viele
   Personen eingeteilt sind.
2. **Autos:** Grafik im Lagebild je Tag und Druckpläne nach Tagen.
3. **GUARD:** Alle haben dort dieselbe E-Mail wie bei Google; kein Abgleich nötig.
4. **Impersonation, zwei Stufen:** Global Admins handeln als jede Person und dürfen ändern, wie im
   DELEGATOR. Alle anderen brauchen ein neues Recht und sehen nur „Mein Plan“ der Person, ohne
   Änderungen.
5. **Chores:** reine Anzahl, je Veranstaltung (jede beginnt bei null).
6. **Getränke:** am eigenen Handy, dazu Striche für andere Personen möglich.
7. **CDN:** Repo `DeutscheModelUnitedNations/cdn-container`, alles unter `cdn/` wird öffentlich. Die
   Bilder kommen dort per Pull Request hinein. Nur die Slack-Bilder ziehen um, die App behält ihre eigenen.
8. **Farbe nach Gruppe:** bei mehreren Gruppen ein schmaler Streifen je Gruppe.
9. **Sättigung:** feste Stufen (1–3, 4–10, ab 11 Personen), an jedem Tag gleich.
10. **Ziehen im Kalender** ändert nur die Zeit, auch bei zwei Spalten nebeneinander.
11. **Klick auf einen Namen** öffnet im selben Tab; „Zurück“ stellt die Ansicht samt Filter wieder her.
12. **Belegung:** Schnittmenge = Personen in allen gewählten Zellen, auch bei gleicher Uhrzeit.
13. **GUARD** mit `@m1212e/sveltekit-oidc`, samt Umstieg auf SvelteKit 3. Impersonation wie im
    DELEGATOR über Logto, aber nicht als andere Global Admins.
14. **„Mein Plan“ einer anderen Person** zeigt genau, was sie selbst sieht, ohne Tage im
    Planungsmodus. Keine bestehende Rolle bekommt das Recht automatisch.
15. **KI-Zugang:** nur noch über GUARD; der eigene OAuth-Server entfällt, sobald das läuft.
16. **Chores** zählen, sobald jemand eingeteilt ist.
17. **Getränke:** auch Alkohol, alle sind volljährig (keine Altersprüfung). Striche lassen sich bis zur
    Abrechnung zurücknehmen. Preise und Abrechnung bleiben; gelöscht wird alles mit der Veranstaltung.

## Paket 1: Kleine Korrekturen

- [x] **Verlauf zurücksetzen schließt das Panel nicht mehr.** `ItemPanel.svelte:988` ruft nach dem
      Zurücksetzen `onClose()`. Stattdessen neu laden und das Panel mit dem neuen Stand füllen (es
      liest seine Startwerte nur einmal beim Öffnen).
- [x] **Lagebild „Jetzt“: Fahrten und Warnungen untereinander.** `@4xl:grid-cols-2` in
      `Lagebild.svelte` entfernen. Vorschlag: Warnungen zuerst.
- [x] **Ort-Karte gesperrt.** Pin lässt sich erst nach Klick auf „Pin versetzen“ umsetzen; nach dem
      Setzen wieder gesperrt. Ohne Pin direkt freigegeben. Heute setzt jeder Klick den Pin
      (`LocationMapGL.svelte`, `onclick`). Zoomen und Verschieben bleiben immer möglich.
- [x] **Fahrt aufteilen** (`SplitTrip.svelte`): Das Auswahlfeld „am Steuer“ entfällt, stattdessen je
      Person ein Lenkrad-Knopf; wer fährt, steht oben (Sortierung gibt es schon). Dazu die falsche Ebene
      des Menüs „Person verschieben“ beheben. Ursache noch offen: erst im Browser nachstellen.
- [ ] **Agenda und Ping ins DMUN-CDN.** Slack lädt die Bilder heute über `ORIGIN/maskottchen/…`
      (`slack.ts:245`). Danach überall die CDN-Adresse, `check-flows.ts` und `docs/betrieb.md`
      anpassen. Dateien im Repo `cdn-container` unter `cdn/maskottchen/` ablegen (Branch und Pull
      Request dort). Erst umstellen, wenn die neuen Adressen antworten; das CDN sperrt
      fremde Referer (Aufrufe ohne Referer gehen), also im Test-Channel ansehen, ob Slack die Bilder lädt.
      **Stand:** Pull Request https://github.com/DeutscheModelUnitedNations/cdn-container/pull/2 offen; Umstellung in
      der App nach dem Merge.

## Paket 2: Grundlage Aussehen

Vor den großen UI-Paketen, weil es fast jede Komponente berührt.

- [x] **Phosphor statt Font Awesome**, wie in DELEGATOR und CHASE: `@phosphor-icons/web`, Standard
      `ph-duotone`, `ph-fill` für aktive Zustände. Rund 130 Stellen, rund 65 verschiedene Icons;
      Lenkrad, Van, Slack, Google und Apple gibt es. Die Font-Awesome-Links in `src/app.html` entfallen.
- [x] **Akzentfarben reduzieren.** Rund 107 Stellen mit primary/accent. Regel: je Ansicht höchstens
      ein gefüllter Primärknopf, Akzent nur für „ausgewählt“; Icons, Überschriften und Balken neutral.
      Die Warn- und Statusfarben bleiben.
- [x] **Mobil:** alle Ansichten bei 390 px durchgehen, „Mein Plan“ zuerst und gründlich, die übrigen so,
      dass nichts abgeschnitten ist und Knöpfe treffbar sind. Am Ende von Paket 6 noch einmal prüfen.
- [x] Vorschlag: Screenshots erst am Ende des Pakets neu machen, einmal für alle.

## Paket 3: Kalender im Ablaufplan

Alles in `ScheduleCalendar.svelte` (heute 96 px pro Stunde fest, nur Klicken).

- [x] **Mauszeiger** als Hand über Terminen.
- [x] **Verschieben** per Drag-and-drop, Raster 15 Minuten; Länge bleibt gleich.
- [x] **Länge ändern** am oberen und unteren Rand.
- [x] **Zoom** der Stundenhöhe (Plus/Minus und Strg + Mausrad), im Browser gemerkt.
- [x] **Mehr Infos nach 2 Sekunden Hover:** Zeit, Ort, Personen, Verantwortliche, Warnungen. Auch bei
      Tastaturfokus. Ersetzt den heutigen `title`-Tooltip.
- [x] **Farben** und **Sättigung** nach Entscheidung 1, 8 und 9. Rot bleibt „läuft gerade“, Farbe nie als einziges Merkmal.
- [x] **Nebeneinander:** zwei Spalten, je Spalte frei wählbar Person(en), Gruppe oder Ort; Auswahl
      in der URL. Auf dem Handy untereinander.
- [x] **Neu: gemeinsame freie Zeit.** In „Nebeneinander“ hervorheben, wann beide Seiten frei sind, wenn in
      beiden Spalten Personen oder Gruppen gewählt sind. Hinweise zählen nicht als belegt, Fahrten schon.
      Mit Selbsttest.
- [x] **Neu: Hinweis auf veraltete Pläne.** Nach einer Änderung zeigt der Ablaufplan „5 Personen haben einen
      veralteten Plan“ mit Link zum Slack-Versand. Dieselbe Abfrage wie dort (`SlackSend.svelte`), nur für
      Personen mit Versandrecht. Gesendet wird weiterhin nur von Hand.

Regeln fürs Ziehen: nur mit `schedule.edit`; Speichern über das bestehende `updateItem` samt
Konfliktprüfung und Verlauf; danach Toast mit „Rückgängig“; abgefahrene Fahrten sind gesperrt; bei
Teilfahrten die bestehende Rückfrage „auch für die anderen?“. Auf Touch-Geräten vorerst kein Ziehen,
damit Scrollen nichts verschiebt. Nur die Zeit ändert sich (Entscheidung 10).

Vorschlag: in drei Schritten bauen (Mauszeiger, Zoom, Farben, Hover; dann Ziehen; dann Nebeneinander).
Selbsttest für Raster, Mindestlänge und Grenzen bei 0 und 24 Uhr.

## Paket 4: Filter und Personen

Vorschlag: zuerst den Filter für Personen und Gruppen in die URL legen; Namen, „Nebeneinander“ und die
Fahrzeugsuche bauen darauf auf.

- [x] **Mehrere Gruppen filtern:** Das Auswahlfeld im Lagebild entfällt. Gruppen kommen in das
      vorhandene Suchfeld (`PersonFilter.svelte`), das schon entfernbare Chips und „Alle entfernen“
      hat. Gewählte Gruppen und Personen werden vereinigt.
- [x] **Personennamen anklickbar**, überall wo sie stehen (Belegung, Wer ist wo, Wege, Fahrten …):
      öffnet den Ablaufplan am selben Tag, gefiltert auf die Person. Dafür den Personenfilter in die URL
      legen. Eine gemeinsame Komponente; ohne `schedule.read` bleibt es Text.
- [x] **Personenliste einzeilig:** eine Zeile je Person über die volle Breite statt zwei Spalten.
      Vorschlag für Spalten: Name, E-Mail, Gruppen, Anwesenheit, fährt nicht, Slack verknüpft, Anzahl
      Einteilungen. Auf dem Handy nur Name und das Wichtigste.
- [x] **Neu: „Belegt“ beim Einteilen.** In der Personenauswahl des Programmpunkts (`PeoplePicker.svelte`)
      steht neben dem Namen, was die Person zur selben Zeit schon hat; dazu ein Filter „nur freie“.
      Einteilen bleibt trotzdem möglich. Hinweise zählen nicht als belegt. Mit Selbsttest.
- [x] **Neu: Orte und Fahrzeuge anklickbar**, wie die Namen. Ein Ort öffnet den Ablaufplan am selben Tag,
      gefiltert auf den Ort samt Unterorten; ein Fahrzeug öffnet seine Fahrten im Lagebild. Ohne das
      nötige Recht bleibt es Text.

## Paket 5: Lagebild und Fahrzeuge

- [x] **Belegung, Hover:** Zeile und Spalte hervorheben, Personenzahl und Ort zeigen.
- [x] **Belegung, Schnittmenge:** mehrere Zellen anwählbar (z. B. Kiel Hbf morgens und Landtag
      abends); darunter die Personen, die in allen gewählten Zellen sind, oder „keine Überschneidung“. Mit Selbsttest.
- [ ] **Wege neu darstellen.** (Bänder als zweite Darstellung gebaut, Standard ist noch die Liste: Ansehen und entscheiden.) Heute Textzeilen je Personengruppe. Vorschlag: Orte als Spalten in
      Reihenfolge des Tages, jede Gruppe mit gleichem Weg als Band, Breite = Personenzahl; Klick zeigt
      Namen und Fahrten. Erst als Entwurf zeigen, dann bauen.
- [x] **Autos grafisch je Tag:** wo welches Fahrzeug steht und fährt, auf Basis des
      Bildfahrplans (`DayChart.svelte`).
- [x] **Fahrzeugpläne drucken** (`/druck?art=fahrzeug`): nach Tagen gegliedert.
- [x] **Icon je Fahrzeug:** neue Spalte `icon` in `vehicles`, feste Auswahl (Auto, Van, Bus,
      Transporter, Taxi, Fahrrad …), angezeigt überall, wo das Fahrzeug steht. Auch beim Kopieren
      einer Veranstaltung übernehmen (`services/copy.ts`).
- [x] **Suche bei Fahrzeugen:** Person und Gruppe wirken dort heute nicht. Vorschlag: Suche nach
      Fahrzeug, Kennzeichen, Ort oder Person; passende Fahrten hervorheben, Fahrzeuge ohne Treffer
      ausblenden.

## Paket 6: Slack-Nachrichten und Einführung

- [x] **Mehr Icons in den Tagesplänen.** Heute nur ℹ️, 📍 und 👑 (`services/schedule.ts`). Dazu Icons für
      Fahrt, selbst fahren, Uhrzeit und Änderungen (neu, geändert, entfällt). Fahrt-Nachrichten
      (`shuttleSlack.ts`) haben schon welche und werden angeglichen.
      Icons erst beim Bauen der Nachricht ergänzen, nicht in Titel oder Zeit von `planRows`: „Nur
      Änderungen“ vergleicht diese Texte und meldete sonst allen alles als geändert.
- [x] **Leerzeilen zwischen den Punkten ausprobieren:** beide Varianten an den Test-Channel schicken,
      vergleichen, eine fest übernehmen. Keine dauerhafte Einstellung.
      (Eingebaut mit Leerzeile; der Vergleich im echten Test-Channel steht noch aus.)
- [x] **Geführte Tour** statt nur „So funktioniert's“: beim ersten Öffnen einer Ansicht anbieten, später
      über einen Hilfe-Knopf. DELEGATOR und CHASE nutzen `driver.js`, DELEGATOR über
      `@deutschemodelunitednations/docs-kit/tour`. Dasselbe Paket verwenden (braucht Phosphor, also
      nach Paket 2). „Schon gesehen“ im Browser merken. Die Texte aus `src/lib/help.ts` werden zu Schritten.

## Paket 7: Login über GUARD, Impersonation, OAuth-Server

Unabhängig vom Rest, aber heikel.

- [x] **Zuerst SvelteKit 3:** `@m1212e/sveltekit-oidc` 0.3.3 verlangt `@sveltejs/kit` ^3, hier läuft
      2.70.4 (DELEGATOR und CHASE: 3.2.0). Zusammen mit dem Login, weil
      `@auth/sveltekit` nur SvelteKit 1 und 2 unterstützt.
- [x] **GUARD (Logto) statt Google**, mit `@m1212e/sveltekit-oidc` wie DELEGATOR und CHASE; löst
      Auth.js in `services/auth.ts` ab. E-Mails sind laut Entscheidung 3 gleich.
      Google direkt fällt damit in der App weg, sofern es nicht als zweiter Weg bleiben soll.
- [x] **Impersonation für Global Admins** wie im DELEGATOR: Token-Tausch über Logto, sichtbarer Hinweis
      mit „Beenden“, Prüfung bei jeder Anfrage, keine zweite gleichzeitig; es gelten nur die Rechte der
      anderen Person. Andere Global Admins lassen sich nicht auswählen (auf dem Server geprüft). Beginn und Ende im Log, der Verlauf nennt auch die echte Person. Braucht
      Zugangsdaten für die Logto-Management-API und geht nur für Personen mit GUARD-Konto. Vorschlag,
      währenddessen gesperrt: echter Slack-Versand, Rollen ändern, KI-Zugang.
- [x] **„Mein Plan“ einer anderen Person ansehen**, mit neuem Recht (`#lib/permissions.ts`), geprüft auf
      dem Server für die Veranstaltung der Person. Nur lesen: kein Abhaken von Fahrten, keine
      Anwesenheit, kein Kalender-Abo-Link. Vorschlag: eigene Leseansicht nach Person statt
      Token-Tausch; geht dann auch ohne GUARD-Konto und lässt sich vor dem Login-Umbau bauen.
      `check-abilities.ts` um das Recht erweitern.
- [x] **KI-Zugang nur über GUARD.** `/mcp` prüft dessen Tokens, wie im DELEGATOR. Danach entfallen der
      eigene OAuth-Server (`src/api/mcp/oauth.ts`, `/mcp/authorize`, `/mcp/token`, `/mcp/register`) und
      `MCP_SECRET`; keine Variable `MCP_OAUTH`. Bestehende Verbindungen müssen neu eingerichtet werden.
      Freigaben, Protokoll und „Trennen“ müssen weiter funktionieren; „Trennen“ löscht heute die Zeile
      in `mcp_grants` und braucht einen Ersatz. Der Mock-OIDC der Tests muss dafür Tokens für `/mcp`
      ausstellen. Registrierung: GUARD kann Metadaten-Adressen als Client-ID,
      aber keine freie Registrierung; andere Assistenten brauchen dort eine eigene App (docs/betrieb.md).

## Paket 8: Chores (später)

- [ ] Programmpunkt als „Aufgabe“ markieren (Spülen, Kochen …), Übersicht je Person: wie oft schon dran,
      wer am seltensten. Beim Einteilen die Zahl neben dem Namen zeigen. Erst zählen, keine
      automatische Verteilung. Jede Aufgabe zählt gleich, gezählt wird je Veranstaltung,
      sobald jemand eingeteilt ist.
- [ ] **Neu: Personen vorschlagen.** Ein Knopf schlägt für eine Aufgabe so viele Personen vor wie gewünscht:
      anwesend, zur selben Zeit frei (wie „Belegt“ aus Paket 4) und mit den wenigsten Aufgaben. Erst nach
      Bestätigung wird eingeteilt. Mit Selbsttest.

## Paket 9: Getränkeliste (Konzept zuerst)

- [ ] Sorten je Veranstaltung, kostenlos oder zum Selbstzahlen. Ein Strich = ein Tipp, bis zur
      Abrechnung rücknehmbar. Preise trägt das Orga-Team nachträglich ein, dann entsteht die Abrechnung je Person.
      Keine Bezahlfunktion. Getippt wird in „Mein Plan“ am eigenen Handy, standardmäßig für sich selbst;
      eine andere Person lässt sich auswählen. Vorschlag: Bei fremden Strichen steht dabei, wer sie
      gemacht hat, und die betroffene Person sieht sie und kann sie zurücknehmen. QR-Code für den
      Kühlschrank. Braucht eigene Tabellen und ein eigenes Recht für Sorten, Preise und Abrechnung.
      Alles wird mit der Veranstaltung gelöscht.
- [ ] **Neu: Abrechnung weitergeben.** Liste je Person kopieren oder für Excel herunterladen (`exceljs` ist
      schon da). Nur mit dem Recht für die Abrechnung.

## Weiter in der Konsole

„Lies PLAN.md, wir starten mit Paket 1.“ Erledigtes hier abhaken; die Datei nach dem letzten Paket löschen.
