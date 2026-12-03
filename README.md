# TMK-Bot – Personalisierte Zeitpläne über Slack

Eine SvelteKit-Anwendung für DMUN e.V., die aus einem zentral gepflegten
**Zeitplan** für jede Person einen **individuellen Ausschnitt** erzeugt und
ihn per Slack-Direktnachricht verschickt. Admins pflegen Personen, Tage und
Programmpunkte direkt in der App (Daten liegen in MySQL), prüfen die
Slack-Treffer und versenden alles in einem Durchgang. Alle anderen
eingeloggten Nutzer sehen ausschließlich ihren eigenen Zeitplan.

---

## Was die App macht

1. **Personen anlegen** – Name, optional eine E-Mail zur eindeutigen
   Zuordnung.
2. **Locations & Gruppen pflegen** – Orte mit Koordinaten (Karte auf
   OpenStreetMap-Basis) und Personen-Gruppen zum Bulk-Zuordnen.
3. **Tage & Programmpunkte pflegen** – pro Tag eine Liste von Punkten
   (Uhrzeit, Programmpunkt, Location) und wer daran teilnimmt.
4. **Pro Person eine Nachricht bauen** – aus allen Programmpunkten, denen die
   jeweilige Person zugeordnet ist.
5. **Slack-Empfänger zuordnen** – über einen Namens-Abgleich, mit Anzeige der
   Treffergüte und manueller Korrekturmöglichkeit.
6. **Versenden** – als Slack-DM an die echten Nutzer oder testweise an einen
   Test-Channel.

Nicht-Admins sehen beim Login stattdessen nur „Mein Plan“: eine
schreibgeschützte Ansicht ihres eigenen Zeitplans, über alle Veranstaltungen,
bei denen sie dabei waren.

### Oberfläche & Corporate Design

Aufbau wie der DMUN-Mitgliedshub: links eine dunkle Seitenleiste mit Logo der
Marke, Veranstaltungsauswahl und Navigation (Mein Plan · Planung: Ablaufplan,
Personen, Gruppen, Orte · Versand: Slack-Versand, Konferenzen & Daten), rechts
die jeweilige Seite. Farben, Schrift (Outfit) und daisyUI-Themes kommen aus
dem Paket `@deutschemodelunitednations/corporate-identity`.

Jede Veranstaltung hat eine **Marke** (DMUN, MUN-SH, MUNBW), eine **Art**
(Konferenz, VBT/Vorbereitungswochenende, EPL-WE) und einen **Jahrgang**. Die
Marke bestimmt Akzentfarbe (Türkis, Rot, Orange), Logo und den
Slack-Workspace; die Seitenleiste wählt Marke → Jahrgang (neuester und
vorheriger fest, ältere unter „Ältere“) → Veranstaltung. Gepflegt wird das
unter „Konferenzen & Daten“.

**Personen** gehören zu Marke + Jahrgang, nicht zu einer einzelnen Veranstaltung:
VBT, Konferenz und EPL-WE von z.B. MUNBW 2027 teilen sich dieselben Personen
(samt E-Mail). Der Ablaufplan bleibt pro Veranstaltung. Ohne Marke oder Jahrgang
hat eine Veranstaltung eigene Personen.

**Gruppen und Orte** haben eine Reichweite: nur diese Veranstaltung (Standard),
der ganze Jahrgang oder – nur Orte – alle Jahrgänge der Konferenz (z.B. alle MUN-SH). Wird die
Veranstaltung gelöscht, der sie gehören, wandern sie an eine andere, in der sie
sichtbar sind.

---

## Rollen & Login

Der Login läuft über eine vorgeschaltete Traefik-Middleware
(`traefik-forward-auth`, Google als Provider). Sie loggt Nutzer:innen per
Google ein und reicht die E-Mail im Header `X-Forwarded-User` an die App
durch – dafür muss die Traefik-Middleware
`authResponseHeaders=X-Forwarded-User` konfiguriert haben, sonst kommt der
Header nie an.

Alternativ macht die App den Login **selbst per OpenID Connect**, sobald
`OIDC_ISSUER` gesetzt ist (Authorization Code Flow mit PKCE, E-Mail aus dem
`userinfo`-Endpoint, Session als signiertes Cookie für 7 Tage, Abmelden in der
Seitenleiste). Beim Provider als Redirect-URI `https://<app>/auth/callback`
eintragen. Der Header wird dann ignoriert.

**Lokal mit Mock-Login:** `npm run dev:oidc` startet MySQL und einen
Mock-OIDC-Provider (`docker-compose.dev.yaml`) und die App mit den Werten aus
`.env.oidc` auf http://localhost:8888. Auf der Login-Seite des Mocks eine
beliebige E-Mail eingeben oder eine Test-Person anklicken; `admin@dev.test` ist
Global Admin, die übrigen über die Ansicht „Rollen“ berechtigen.

Anonymisierte Testdaten (nicht im Repo, `dev/seed.sql`) ersetzen die komplette
Dev-Datenbank inkl. Rollen für `planung@`, `versand@` und `lesen@dev.test`:
`docker compose -f docker-compose.dev.yaml exec -T mysql mysql -umasterplan -pmasterplan masterplan < dev/seed.sql`

- **Global Admin**, wenn die E-Mail in `ADMIN_EMAILS` steht (kommagetrennt).
  Hat immer alle Berechtigungen und lässt sich in der App nicht entziehen.
- **Rollen** bündeln einzelne Berechtigungen (Liste in `src/lib/permissions.ts`,
  z.B. `schedule.edit`, `people.read`, `slack.send_live`, `roles.manage`) und
  werden in der Ansicht „Rollen“ per E-Mail zugewiesen – entweder für **alle
  Veranstaltungen** oder für **einen Jahrgang** (Marke + Jahr, z.B. MUNBW 2027 –
  gilt dann für VBT, Konferenz und EPL-WE gleichermaßen). `….edit` schließt `….read` ein,
  `slack.send_live` schließt `slack.send_test` ein. Beim ersten Start werden die
  Startrollen *Planung*, *Versand* und *Lesen* angelegt; danach frei editierbar.
- Rollen ändern darf nur, wer `roles.manage` für alle Veranstaltungen hat;
  zuweisen auch, wer es nur für eine hat – und niemand kann Berechtigungen
  vergeben, die er/sie im jeweiligen Geltungsbereich nicht selbst hat.
- **Alle** sehen außerdem ihren eigenen Zeitplan, zugeordnet über ihre
  Login-E-Mail (siehe unten). Wer keine Rolle hat, sieht nur den.

### Zuordnung Login-E-Mail → Person

Beim Login zählt **nur eine explizit hinterlegte E-Mail**: Jede Person, bei
der genau die Login-E-Mail eingetragen ist, gehört zu diesem Login – über
alle Konferenzen hinweg. Wer bei mehreren Konferenzen (oder Jahrgängen)
dabei war, sieht also alle davon und wählt oben aus, welche angezeigt wird;
neueste zuerst. Geraten wird nicht mehr: ein falscher Treffer würde fremde
Zeitpläne aller Jahrgänge offenlegen. Ohne hinterlegte E-Mail sieht die
Person "kein Zeitplan gefunden", bis jemand mit `people.edit` die Adresse in der
Personenverwaltung einträgt. Das Schema `v.nachname@dmun.de` (erster
Buchstabe des Vornamens + Nachname) dient dort nur noch als Vorschlag.

---

## Funktionen im Detail

### Intelligenter Namens-Abgleich (Slack)
Die Zuordnung Personen-Name → Slack-Nutzer läuft über einen normalisierten,
token-sortierten **Jaro-Winkler-Vergleich** kombiniert mit einer
Token-Überschneidung. Damit werden zuverlässig erkannt: vertauschte
Reihenfolge, fehlende Zweit-/Mittelnamen, Umlaute/Akzente, kleinere
Tippfehler.

Für jede Person zeigt die App die **Ähnlichkeit in Prozent** und eine
farbige Bewertung:

- 🟢 **Sicher** (≥ 90 %)
- 🟡 **Unsicher** (75–89 %) – bitte kurz prüfen
- 🔴 **Kein guter Treffer** (< 75 %)

Der Slack-Empfänger lässt sich pro Person über ein durchsuchbares Feld
manuell korrigieren.

### Lesbare Nachrichten-Vorschau
Jede Nachricht wird pro Empfänger als Karte mit Klartext-Vorschau angezeigt.
Über das Empfänger-Feld und den **„Senden"-Schalter** lässt sich jede Karte
einzeln anpassen oder ausschließen.

### Umgang mit leeren Zeitplänen
Personen ohne einen einzigen Programmpunkt werden mit dem Hinweis
**„Leerer Zeitplan"** markiert, aber nicht automatisch entfernt. Über den
Button **„Leere Zeitpläne ausschließen"** lassen sich alle leeren mit einem
Klick vom Versand ausnehmen.

### Sicherheitsabfrage vor echtem Versand
Solange **„An Test-Channel senden"** aktiv ist, gehen alle Nachrichten an den
hinterlegten Test-Channel. Wird der Schalter deaktiviert, erscheint vor dem
echten Versand eine **Bestätigungsabfrage** mit Übersicht (Anzahl sicherer,
unsicherer, schlechter Treffer und leerer Zeitpläne).

### Mehrere Workspaces
Die App kann zwischen vier Slack-Workspaces wechseln: **MUNBW**, **MUNBB**,
**MUN-SH** und **DMUN**. Beim Wechsel werden Token und Test-Channel des
jeweiligen Workspace übernommen. Wird eine Veranstaltung mit Marke gewählt,
springt der Workspace automatisch auf den passenden; von Hand lässt er sich
unter „Slack-Versand“ ändern (z.B. auf MUNBB). Alle Slack-Funktionen sind nur
für Admins erreichbar.

### Locations mit Karte
Locations haben einen Namen und optional eine Koordinate (Klick auf die
Karte beim Anlegen). Ist ein Programmpunkt mit einer Location verknüpft,
sehen sowohl Admins (im Editor) als auch die betroffenen Personen (im
eigenen Zeitplan) eine kleine OpenStreetMap-Karte mit Marker dazu – keine
API-Keys nötig, die Kartenkacheln kommen direkt von OSM.

### Gruppen
Gruppen sind nur ein Zuordnungs-Werkzeug: eine benannte Menge von Personen,
die sich beim Bearbeiten eines Programmpunkts mit einem Klick komplett
hinzufügen lässt, statt jede Person einzeln anzuhaken. Einzelne Personen
lassen sich danach trotzdem noch abwählen.

### Tage mit Datum
Tage werden als Tabs angezeigt und können optional ein Datum haben. Ist
ein Tag heute, wird er markiert und beim Öffnen vorausgewählt. Der Kalender
zeigt dann eine Linie mit der aktuellen Uhrzeit, hebt laufende
Programmpunkte hervor, graut vergangene aus und nennt oben, was gerade
läuft und was als Nächstes kommt.

### Import & Export (Excel / Google Sheets)
Bestehende Masterpläne lassen sich übernehmen, statt sie abzutippen – im
gleichen Format wie die bisherigen Google Sheets:

- **ein Blatt pro Tag**, zuerst Kopfspalten (`Uhrzeit`, `Bis`,
  `Programmpunkt`, `Ort`, `Team Info`, optional `Datum`), danach **eine
  Spalte pro Person** mit `1` (oder `x`) für "nimmt teil". Spalten, die mit
  `Summe`, `Mapping` oder `Gruppe` beginnen, zählen nicht als Person.
- eine Spalte `Mapping`/`Gruppe` im Tagesblatt wie im alten Tool: dort
  eingetragene Gruppen (`Vorstand;Presse`) oder `Alle` werden der Zeile
  zugeordnet.
- optional ein Blatt **Gruppen/Mapping** (Spalte A Gruppe, B Personen mit
  `;` getrennt), **Personen** (Name, E-Mail) und **Orte** (Name, Lat, Lng).

Quelle ist entweder eine hochgeladene `.xlsx` (in Google Sheets: Datei →
Herunterladen → Microsoft Excel) oder direkt der Link zu einem Sheet, das
per "Jeder mit dem Link" freigegeben ist. Sind `GOOGLEAUTH_EMAIL` und
`GOOGLEAUTH_SECRET` (Service-Account, wie im alten Tool) gesetzt, reicht es
stattdessen, das Sheet für diese Adresse freizugeben – der Import-Dialog
zeigt sie an. Ohne die beiden Variablen bleibt es bei der Link-Freigabe. Vor dem Speichern zeigt der
Dialog pro Blatt die erkannten Spalten und eine Vorschau; beides lässt sich
anpassen. Personen, Orte und Gruppen werden über den Namen zugeordnet und
fehlende angelegt. Ein erneuter Import ersetzt gleichnamige Tage.

Der Export schreibt eine `.xlsx` in genau diesem Format – sie lässt sich
also z.B. als Vorlage für eine neue Konferenz wieder importieren.

---

## Slack-API-Token erstellen

Die App benötigt pro Workspace ein **Bot-Token** (beginnt mit `xoxb-`).

1. **App anlegen** – auf <https://api.slack.com/apps> einloggen, *„Create New
   App" → „From scratch"*, Namen vergeben, Ziel-Workspace wählen.
2. **Bot Token Scopes** hinzufügen: `chat:write`, `users:read`,
   `channels:read`, `groups:read`, `im:read`, `mpim:read`, `im:write`.
3. **App installieren** – *„Install to Workspace"* → *„Allow"*.
4. **Token kopieren** – das **Bot User OAuth Token** in die passende
   Umgebungsvariable eintragen (`SLACK_TOKEN_MUNBW`, `_MUNBB`, `_MUNSH` oder
   `_DMUN`).
5. **Bot in den Test-Channel einladen** – `/invite @DeinAppName`, die
   Channel-ID gehört in die passende `TEST_CHANNEL_*`-Variable.

Bot-Token nie in den Code oder ins Repository schreiben, sondern
ausschließlich als Umgebungsvariable setzen.

---

## Konfiguration (Umgebungsvariablen)

| Variable | Zweck |
|----------|-------|
| `SLACK_TOKEN_MUNBW` / `_MUNBB` / `_MUNSH` / `_DMUN` | Slack-Bot-Token je Workspace |
| `TEST_CHANNEL_MUNBW` / `_MUNBB` / `_MUNSH` / `_DMUN` | Channel-ID für Testversand je Workspace |
| `AUTH_EMAIL_HEADER` | Header mit der Login-E-Mail (Default `X-Forwarded-User`) |
| `OIDC_ISSUER` / `OIDC_CLIENT_ID` / `OIDC_CLIENT_SECRET` | Eigener OIDC-Login statt Header (optional) |
| `SESSION_SECRET` | Signiert das Session-Cookie beim OIDC-Login, mind. 32 Zeichen |
| `ADMIN_EMAILS` | Kommagetrennte Liste der Global Admins (haben immer alle Berechtigungen) |
| `DATABASE_URL` | MySQL-Verbindung als URL (`mysql://user:pass@host:port/db`), hat Vorrang vor den einzelnen `DB_*`-Variablen |
| `DB_HOST` / `DB_PORT` / `DB_USER` / `DB_PASSWORD` / `DB_NAME` | MySQL-Zugangsdaten (Alternative zu `DATABASE_URL`) |
| `TZ` | Zeitzone des Containers (`Europe/Berlin`) |

---

## Starten

```bash
cp .env.example .env   # ausfuellen
docker compose up --build
```

Startet die App **und** eine MySQL-Datenbank (Volume `masterplan-mysql`) für
lokales Testen. Die App ist unter `http://localhost:8080` erreichbar. Diese
`docker-compose.yaml` ist bewusst ohne Traefik gehalten, damit sie überall
einfach hochfährt.

### Echtes Deployment (hinter Traefik)

Die Traefik-Labels (Middleware `dmun-team-auth`, Host-Regel, TLS) liegen in
einem eigenen Overlay, das nur beim scharfen Deployment dazukommt:

```bash
docker compose -f docker-compose.yaml -f docker-compose.prod.yaml up -d --build
```

Setzt ein extern erreichbares `traefik`-Docker-Netzwerk voraus.

### Lokale Entwicklung

```bash
npm install
npm run dev
```

Braucht eine erreichbare MySQL-Instanz (Env-Vars s. o., z. B. per
`docker compose up mysql`) sowie – um Admin- bzw. Nutzeransicht zu testen –
einen `X-Forwarded-User`-Header, den man ohne die vorgeschaltete
Traefik-Middleware z. B. per Browser-Extension (etwa ModHeader) oder per
`curl` setzt.

---

## Hinweise & Grenzen

- **Erst testen:** Vor dem ersten echten Versand einmal mit aktivem
  Test-Channel durchlaufen.
- **Treffer immer kontrollieren:** Besonders gelbe und rote Bewertungen vor
  dem Versand prüfen.
- **E-Mails hinterlegen:** Nur Personen mit hinterlegter E-Mail sehen ihren
  Zeitplan. Beim Import oder Anlegen also die Adressen gleich mitpflegen.

---

*Ursprünglich als R-/Shiny-Anwendung von Maximilian Ilzhöfer für DMUN e.V.,
seither auf SvelteKit/MySQL portiert.*
