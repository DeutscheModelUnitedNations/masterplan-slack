# Betrieb

Einrichten, Konfiguration und Deployment. Was die App kann, steht im Handbuch (`docs/handbuch/`, in der App unter `/hilfe`).

## Starten

```bash
cp .env.example .env   # ausfuellen
docker compose up --build
```

Startet die App **und** eine PostgreSQL-Datenbank (Volume `masterplan-postgres`).
Beim Start spielt der Container die Migrationen ein und legt – solange es noch
keine Rolle gibt – die Startrollen an. Die App ist unter `http://localhost:8080`
erreichbar. Diese `docker-compose.yaml` ist bewusst ohne Traefik gehalten, damit
sie überall einfach hochfährt.

### Echtes Deployment (hinter Traefik)

Host-Regel und TLS liegen in einem eigenen Overlay, das nur beim scharfen
Deployment dazukommt (eine Forward-Auth-Middleware braucht es nicht mehr, den
Login macht die App selbst):

```bash
docker compose -f docker-compose.yaml -f docker-compose.prod.yaml up -d --build
```

Setzt ein extern erreichbares `traefik`-Docker-Netzwerk voraus.

## „Mein Plan“ ohne Netz

Ein Service Worker (`src/service-worker`, `src/lib/offline.ts`) behält im Browser den eigenen Plan, die Seite und ihre
Dateien. Mit Netz kommt die Seite immer vom Server, ein Deployment wirkt also sofort. Er braucht HTTPS. `/logout` löscht
den Speicher; als andere Person angemeldet wird nichts gespeichert. Im Dev-Server ist er aus (`check-offline`).

## Nur eine Instanz

Die App hält einiges nur im eigenen Speicher und läuft deshalb **als genau ein Container**:

- **Live-Aktualisierung** (`src/api/services/live.ts`): Speichert jemand, hören das nur Browser, die
  mit demselben Container verbunden sind. Bei zweien sähen die anderen Änderungen erst beim nächsten
  Laden.
- **Erneuern der Anmeldung** (`src/api/services/sharedRefresh.ts`): Gleichzeitige Anfragen einer Sitzung
  lösen das Refresh-Token nur einmal ein. Bei zwei Containern könnte GUARD die Sitzung deshalb beenden.
- **Shuttle-Bot** (`src/api/services/shuttleBot.ts`): Jeder Container hätte seine eigene
  Warteschlange; Nachrichten zu Fahrten gingen doppelt raus.

Also nicht skalieren und beim Deployment „erst stoppen, dann starten“ statt eines Rolling Updates
wählen. Für mehrere Instanzen bräuchte es Postgres `LISTEN/NOTIFY` für die Live-Signale, das
Erneuern der Anmeldung über die Datenbank und eine Sperre für den Bot.

## Gesundheitsprüfung

`GET /healthz` antwortet ohne Login mit `200 ok`, solange die App läuft und die Datenbank antwortet,
sonst mit `503`. Das Image hat dafür einen Docker-`HEALTHCHECK`; Traefik oder Dokploy können dieselbe
Adresse nutzen.

## Login

Den Login macht die App selbst über **GUARD** (Logto), wie DELEGATOR und CHASE; technisch geht jeder
OIDC-Anbieter. Dort die App als „Traditional Web“ anlegen und eintragen:

- Redirect-URI: `https://<app>/auth/login-callback`
- Post-Logout-URI: `https://<app>/auth/logout-callback`

Client-ID und Secret kommen in `AUTH_OIDC_ID` und `AUTH_OIDC_SECRET`, der Issuer (bei Logto
`https://<guard>/oidc`) in `AUTH_OIDC_ISSUER`. Die App braucht nur die bestätigte E-Mail-Adresse: Ohne
Adresse oder mit einer unbestätigten kommt niemand hinein. Die Sitzung sind die Tokens des Anbieters in
httpOnly-Cookies; sie endet nach 7 Tagen ohne Nutzung oder wenn der Anbieter sie beendet. Abmelden geht
über die Seitenleiste und meldet auch bei GUARD ab.

Ohne `AUTH_OIDC_RESOURCE` gibt Logto Access-Tokens aus, zu denen die App bei jeder Anfrage dort nachfragt.
Mit einer in GUARD angelegten API-Resource prüft sie die Tokens selbst, das ist schneller.

**Als andere Person anmelden** (nur Global Admins, wie im DELEGATOR) braucht in GUARD zusätzlich eine
Machine-to-Machine-App mit Zugriff auf die Management-API, deren ID und Secret in `AUTH_OIDC_M2M_ID` und
`AUTH_OIDC_M2M_SECRET` kommen, und `AUTH_OIDC_RESOURCE`; außerdem muss die App dort den Token-Tausch
(Token Exchange) dürfen. Fehlen die Zugangsdaten, erscheint der Knopf nicht. Beginn und Ende stehen im
Log des Containers. Es klappt nur für Personen, die sich schon einmal in TMK-Bot angemeldet haben.

Global Admins stehen in `ADMIN_EMAILS`; alle anderen Berechtigungen vergeben Rollen in der App (siehe
[Handbuch: Rollen](handbuch/rollen.md)).

## Konfiguration (Umgebungsvariablen)

| Variable                                                 | Zweck                                                                                                                                   |
| -------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------- |
| `SLACK_TOKEN_MUNBW` / `_MUNSH` / `_DMUN`                 | Slack-Bot-Token je Workspace                                                                                                            |
| `SLACK_SIGNING_SECRET_MUNBW` / `_MUNSH` / `_DMUN`        | Signing Secret je Workspace, für die Knöpfe in den Nachrichten zu Fahrten                                                               |
| `TEST_CHANNEL_MUNBW` / `_MUNSH` / `_DMUN`                | Channel-ID für Testversand je Workspace                                                                                                 |
| `AUTH_OIDC_ISSUER` / `AUTH_OIDC_ID` / `AUTH_OIDC_SECRET` | Login-Anbieter (GUARD), siehe oben                                                                                                      |
| `AUTH_OIDC_RESOURCE`                                     | Optional: API-Resource in GUARD                                                                                                         |
| `AUTH_OIDC_M2M_ID` / `_SECRET` / `_RESOURCE`             | Optional: Management-API von GUARD, für „Als diese Person anmelden“; `_RESOURCE` nur, wenn ihre Kennung nicht `https://<guard>/api` ist |
| `MCP_RESOURCE`                                           | Schaltet den MCP-Server für KI-Assistenten ein: `https://<app>/mcp`, dieselbe Adresse wie die API-Resource in GUARD (leer = aus)        |
| `ORIGIN`                                                 | Öffentliche Adresse der App (hinter einem Proxy wichtig)                                                                                |
| `ADMIN_EMAILS`                                           | Kommagetrennte Liste der Global Admins (haben immer alle Berechtigungen)                                                                |
| `DATABASE_URL`                                           | PostgreSQL-Verbindung (`postgres://user:pass@host:port/db`); in `docker-compose.yaml` aus `POSTGRES_PASSWORD` gebaut                    |
| `GOOGLEAUTH_EMAIL` / `GOOGLEAUTH_SECRET`                 | Optional: Service-Account für den Sheets-Import                                                                                         |
| `TZ`                                                     | Zeitzone des Containers (`Europe/Berlin`)                                                                                               |

## Slack-API-Token erstellen

Die App benötigt pro Workspace ein **Bot-Token** (beginnt mit `xoxb-`).

1. **App anlegen** – auf <https://api.slack.com/apps> einloggen, _„Create New
   App" → „From scratch"_, Namen vergeben, Ziel-Workspace wählen.
2. **Bot Token Scopes** hinzufügen: `chat:write`, `users:read`,
   `channels:read`, `groups:read`, `im:read`, `mpim:read`, `im:write`,
   `chat:write.customize` (Absender Agenda und Ping, siehe unten).
3. **App installieren** – _„Install to Workspace"_ → _„Allow"_.
4. **Token kopieren** – das **Bot User OAuth Token** in die passende
   Umgebungsvariable eintragen (`SLACK_TOKEN_MUNBW`, `_MUNSH` oder `_DMUN`).
5. **Bot in den Test-Channel einladen** – `/invite @DeinAppName`, die
   Channel-ID gehört in die passende `TEST_CHANNEL_*`-Variable.

Für die **Nachrichten zu Fahrten** zusätzlich, je Workspace:

6. Scope `users:read.email` hinzufügen und die App neu installieren.
7. _Interactivity & Shortcuts_ einschalten, Request URL
   `https://<app>/api/slack/munbw` (bzw. `/munsh`, `/dmun`).
8. _Basic Information → Signing Secret_ als `SLACK_SIGNING_SECRET_MUNBW`
   (bzw. `_MUNSH`, `_DMUN`) setzen.

**Knöpfe lokal testen (Socket Mode):** Slack erreicht `localhost` nicht, deshalb
baut die App die Verbindung selbst auf. Dafür eine **eigene Slack-App** anlegen, nicht
die produktive: Socket Mode schaltet bei ihr die Request URL ab.

1. App mit denselben Scopes wie oben anlegen (inkl. `users:read.email`), _Interactivity_ einschalten.
2. _Socket Mode_ einschalten, App-Level-Token mit Scope `connections:write` erzeugen (`xapp-…`).
3. App installieren und in einen Test-Channel einladen.
4. In `.env.oidc.local` (nicht im Git) für den passenden Workspace `SLACK_TOKEN_…`,
   `SLACK_APP_TOKEN_…` und `TEST_CHANNEL_…` setzen, dann `bun run dev:oidc` neu starten.
5. Klicken darf nur, wessen Slack-E-Mail in der lokalen Datenbank in der Fahrt sitzt
   oder eine Rolle mit `shuttles.edit` hat.

Einen Tunnel auf den Dev-Server vermeiden: Sein Mock-Login lässt jede E-Mail-Adresse hinein.

Bot-Token, App-Token und Signing Secret nie in den Code oder ins Repository schreiben, sondern
ausschließlich als Umgebungsvariable setzen.

### Absender: Agenda und Ping

Die App schickt unter zwei Namen: **Agenda (TMK-Bot)**, der Pinguin, schickt Geplantes (Tagespläne aus
„Slack-Versand“), **Ping (TMK-Bot)**, die Taube, was unterwegs passiert (Nachrichten zu Fahrten,
Erinnerungen, Meldungen an den Orga-Channel). Dafür braucht jede Slack-App den Scope
`chat:write.customize`; danach die App neu installieren. Fehlt er, geht alles wie bisher unter dem Namen
der App raus. Die Bilder lädt Slack aus dem DMUN-CDN
(`https://cdn.dmun.de/cdn/maskottchen/agenda-kopf.png` bzw. `ping-kopf.png`, Repo `cdn-container`).
Als Profilbild der Slack-App selbst passt `static/maskottchen/duo-kopf.png` (von Hand in der App-Konfiguration hochladen).

## Google Sheets

`GOOGLEAUTH_EMAIL` und `GOOGLEAUTH_SECRET` (Service-Account) erlauben Import aus und Export in
Google Sheets, die für diese Adresse freigegeben sind. Für den Export muss im Google-Cloud-Projekt
des Service-Accounts die _Google Drive API_ eingeschaltet sein. Der Service-Account gilt für alle
Projekte: Wer `data.import` bzw. `data.export` für irgendeine Veranstaltung hat, kann jedes Sheet lesen
bzw. überschreiben, das für diese Adresse freigegeben ist, auch eines anderen Projekts oder Jahrgangs.
Dafür muss man allerdings den Link (die nicht erratbare ID) des Sheets kennen. Beide Berechtigungen deshalb nur
an vertrauenswürdige Leute vergeben, Sheets nur so lange wie nötig freigeben und Links nicht
herumreichen.

## KI-Assistenten (MCP)

`MCP_RESOURCE` schaltet den MCP-Server unter `/mcp` ein; leer antwortet er mit 404. Angemeldet wird bei
GUARD, TMK-Bot prüft nur dessen Tokens (wie der DELEGATOR). Einrichten:

1. In GUARD eine **API-Resource** mit genau der Adresse `https://<app>/mcp` anlegen und dieselbe Adresse
   als `MCP_RESOURCE` setzen. Nicht dieselbe wie `AUTH_OIDC_RESOURCE` nehmen, sonst gälten die Tokens der
   Browser-Sitzung auch hier.
2. **Assistenten bei GUARD zulassen.** GUARD kennt keine freie Registrierung (`registration_endpoint`),
   aber Metadaten-Adressen als Client-ID (`client_id_metadata_document_supported`, Stand Dezember 2026).
   Assistenten, die das können, brauchen nur `https://<app>/mcp`. Für alle anderen in GUARD je Assistent
   eine Drittanbieter-App anlegen (Redirect-URI laut dessen Anleitung) und die Client-ID weitergeben.

GUARD nennt in diesen Tokens nur das Konto, nicht die E-Mail. Welche E-Mail dazu gehört, merkt sich die App
beim Login im Browser (Tabelle `accounts`); wer noch nie angemeldet war, wird mit einem Hinweis abgewiesen.
„Trennen“ sperrt einen Assistenten in TMK-Bot sofort, auch wenn GUARD ihm weiter Tokens gibt.

Die erfundenen Namen für Assistenten hängen an `AUTH_OIDC_SECRET`: Ein neues Secret ändert sie alle.
