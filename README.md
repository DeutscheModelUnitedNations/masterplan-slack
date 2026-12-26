# TMK-Bot – Persönliche Pläne über Slack

Eine SvelteKit-Anwendung für DMUN e.V., die aus einem zentral gepflegten
**Masterplan** für jede Person einen **individuellen Ausschnitt** erzeugt und
ihn per Slack-Direktnachricht verschickt. Admins pflegen Personen, Tage und
Programmpunkte direkt in der App (Daten liegen in PostgreSQL), prüfen die
Slack-Treffer und versenden alles in einem Durchgang. Alle anderen
eingeloggten Personen sehen ausschließlich ihren eigenen Plan.

## Was die App macht

1. **Personen anlegen** – Name, optional eine E-Mail zur eindeutigen
   Zuordnung.
2. **Orte & Gruppen pflegen** – Orte mit Koordinaten (Karte auf
   OpenStreetMap-Basis) und Gruppen, um viele Personen auf einmal einzuteilen.
3. **Tage & Programmpunkte pflegen** – pro Tag eine Liste von
   Programmpunkten (Uhrzeit, Titel, Ort) und wer dafür eingeteilt ist.
4. **Pro Person eine Nachricht bauen** – aus allen Programmpunkten, für die die
   jeweilige Person eingeteilt ist.
5. **Slack-Konten zuordnen** – über das gespeicherte Konto, die E-Mail oder den Namen, mit Anzeige der
   Treffergüte und manueller Korrekturmöglichkeit.
6. **Versenden** – als Slack-DM an die Personen selbst oder testweise an einen
   Test-Channel.

Dazu kommen Shuttles mit Lagebild und Slack-Nachrichten zu Fahrten, „Mein Plan“ mit Kalender-Abo
für alle, Import und Export als Excel oder Google Sheet und ein Zugang für KI-Assistenten.

## Einrichten

### Lokal ausprobieren und entwickeln

Braucht [Bun](https://bun.sh) und Docker, aber keine eigene `.env`: Die Werte stehen in `.env.oidc`.

```bash
bun install
bun run dev:oidc       # Postgres + Mock-Login + App auf http://localhost:8888
bun run db:seed:demo   # in einem zweiten Terminal, einmalig: Demo-Veranstaltung mit erfundenen Daten
```

Anmelden als `admin@dev.test` (Global Admin). Gibt es eine `.env`, liest der Dev-Server sie mit: Echte
Slack-Tokens darin gelten dann auch lokal.

### Auf einem Server betreiben

Braucht Docker mit Compose und einen OIDC-Anbieter für den Login (bei uns GUARD).

1. **Konfiguration anlegen:** `cp .env.example .env`. Für den Start nötig sind `POSTGRES_PASSWORD`, die drei
   Login-Werte `AUTH_OIDC_ISSUER`, `AUTH_OIDC_ID`, `AUTH_OIDC_SECRET`, dazu `ORIGIN` und `ADMIN_EMAILS`.
2. **App beim Login-Anbieter eintragen**, mit Redirect-URI `https://<app>/auth/login-callback` und
   Post-Logout-URI `https://<app>/auth/logout-callback` ([Details](docs/betrieb.md#login)).
3. **Slack-App je Workspace anlegen**, Bot-Token und Test-Channel eintragen
   ([Anleitung](docs/betrieb.md#slack-api-token-erstellen)). Geht auch später; ohne Token funktioniert nur
   Slack nicht.
4. **Starten:** `docker compose up -d --build`. Der Container spielt die Migrationen ein und legt die Startrollen
   an. Die App läuft auf `http://localhost:8080`, `/healthz` antwortet mit `200`, wenn alles läuft.
5. **Anmelden** mit einer Adresse aus `ADMIN_EMAILS`, die erste Veranstaltung anlegen und Rollen vergeben.

Hinter Traefik kommt `docker-compose.prod.yaml` dazu; dort die Domain anpassen
([Deployment](docs/betrieb.md#echtes-deployment-hinter-traefik)). Immer nur **eine** Instanz betreiben
([warum](docs/betrieb.md#nur-eine-instanz)).

## Umgebungsvariablen (`.env`)

Die App liest sie beim Start: Nach einer Änderung `docker compose up -d` ausführen. Leer zählt wie nicht gesetzt.
`.env` nie committen.

### Grundlagen

| Variable            | Nötig            | Bedeutung                                                                                                                                                                                              |
| ------------------- | ---------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| `POSTGRES_PASSWORD` | ja               | Passwort der mitgelieferten Datenbank. Nur Buchstaben und Ziffern nehmen, denn es wird Teil einer URL. Gilt ab dem ersten Start; ein neuer Wert ändert das Passwort einer bestehenden Datenbank nicht. |
| `DATABASE_URL`      | nur ohne Compose | PostgreSQL-Verbindung, `postgres://user:passwort@host:port/db`. `docker-compose.yaml` baut sie selbst aus `POSTGRES_PASSWORD` und ignoriert den Wert aus `.env`.                                       |
| `ORIGIN`            | ja               | Öffentliche Adresse der App ohne Schrägstrich am Ende, z. B. `https://tmk.example.org`. Daraus entstehen die Login-Adressen und Links in Slack-Nachrichten. Mit Compose sonst `http://localhost:8080`. |
| `ADMIN_EMAILS`      | ja               | Login-E-Mails der Global Admins, mit Komma getrennt. Sie haben immer alle Berechtigungen; alle anderen bekommen sie über Rollen in der App.                                                            |
| `TZ`                | nein             | Zeitzone. In `docker-compose.yaml` fest auf `Europe/Berlin`, der Wert aus `.env` zählt nur ohne Compose.                                                                                               |

### Login (GUARD oder ein anderer OIDC-Anbieter)

| Variable                                   | Nötig | Bedeutung                                                                                                                                                                           |
| ------------------------------------------ | ----- | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `AUTH_OIDC_ISSUER`                         | ja    | Adresse des Anbieters, bei Logto `https://<guard>/oidc`.                                                                                                                            |
| `AUTH_OIDC_ID`                             | ja    | Client-ID der dort angelegten App.                                                                                                                                                  |
| `AUTH_OIDC_SECRET`                         | ja    | Client-Secret dazu. Daraus entstehen auch die erfundenen Namen für KI-Assistenten: Ein neues Secret ändert sie alle.                                                                |
| `AUTH_OIDC_RESOURCE`                       | nein  | Kennung einer API-Resource in GUARD. Damit prüft die App Tokens selbst, statt bei jeder Anfrage nachzufragen (schneller).                                                           |
| `AUTH_OIDC_M2M_ID`, `AUTH_OIDC_M2M_SECRET` | nein  | Machine-to-Machine-App mit Zugriff auf die Management-API, für „Als diese Person anmelden“ (nur Global Admins). Braucht bei GUARD auch `AUTH_OIDC_RESOURCE`. Leer: Der Knopf fehlt. |
| `AUTH_OIDC_M2M_RESOURCE`                   | nein  | Kennung der Management-API, nur wenn sie nicht `https://<guard>/api` ist.                                                                                                           |

### Slack

Jede Variable gibt es je Workspace, mit der Endung `_MUNBW`, `_MUNSH` oder `_DMUN`. Nur die Workspaces ausfüllen,
die gebraucht werden.

| Variable                 | Nötig           | Bedeutung                                                                                                                          |
| ------------------------ | --------------- | ---------------------------------------------------------------------------------------------------------------------------------- |
| `SLACK_TOKEN_…`          | für Slack       | Bot-Token (`xoxb-…`), zum Lesen der Konten und Versenden der Nachrichten.                                                          |
| `TEST_CHANNEL_…`         | für Testversand | ID des Channels (`C…`), in den der Testversand geht. Der Bot muss dort Mitglied sein.                                              |
| `SLACK_SIGNING_SECRET_…` | für Fahrten     | Signing Secret der Slack-App. Damit prüft die App, dass Klicks auf Knöpfe in den Nachrichten zu Fahrten von Slack kommen.          |
| `SLACK_APP_TOKEN_…`      | nur lokal       | App-Level-Token (`xapp-…`) für den Socket Mode, um die Knöpfe ohne öffentliche Adresse zu testen. Compose reicht ihn nicht weiter. |
| `SLACK_API_URL`          | nur Tests       | Ohne Endung: Adresse eines nachgebauten Slack-Servers statt des echten. Im Betrieb nie setzen.                                     |

### Zusatzfunktionen

| Variable            | Nötig | Bedeutung                                                                                                                                                                                                                                                |
| ------------------- | ----- | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `MCP_RESOURCE`      | nein  | Schaltet den Zugang für KI-Assistenten ein: `https://<app>/mcp`, genau so auch als API-Resource in GUARD angelegt und nicht dieselbe wie `AUTH_OIDC_RESOURCE`. Leer: aus ([Einrichtung](docs/betrieb.md#ki-assistenten-mcp)).                            |
| `GOOGLEAUTH_EMAIL`  | nein  | Adresse eines Google-Service-Accounts. Für diese Adresse freigegebene Sheets lassen sich importieren und überschreiben. Leer: Import nur aus Sheets mit „Jeder mit dem Link“, kein Export nach Google Sheets ([Details](docs/betrieb.md#google-sheets)). |
| `GOOGLEAUTH_SECRET` | nein  | Dessen `private_key` aus der JSON-Schlüsseldatei, in einer Zeile mit `\n` statt Zeilenumbrüchen.                                                                                                                                                         |

## Dokumentation

- [Handbuch](docs/handbuch/einstieg.md) – alle Funktionen mit Bildern, in der App unter `/hilfe`
- [Betrieb](docs/betrieb.md) – Login, Slack-App, Deployment, Gesundheitsprüfung
- [Entwicklung](docs/entwicklung.md) – lokal arbeiten, Prüfungen, Demo-Daten, KI-Schnittstelle, Regeln
- [`CLAUDE.md`](CLAUDE.md) – Architektur im Überblick (englisch)

---

_Ursprünglich als R-/Shiny-Anwendung von Maximilian Ilzhöfer für DMUN e.V.,
seither auf SvelteKit/PostgreSQL portiert._
