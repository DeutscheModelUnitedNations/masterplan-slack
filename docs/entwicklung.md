# Entwicklung

Für alle, die am Code arbeiten. Eine Übersicht über Aufbau und Datenmodell steht in
[`CLAUDE.md`](../CLAUDE.md) (englisch, auch für KI-Assistenten gedacht).

## Lokal starten

```bash
bun install
bun run dev:oidc       # Postgres + Mock-Login + Migrationen + Dev-Server auf http://localhost:8888
bun run db:seed:demo   # einmalig: Demo-Veranstaltung DMUN 2089 mit erfundenen Daten
```

`dev:oidc` startet PostgreSQL (Port 5434) aus `docker-compose.dev.yaml` und die App mit den Werten aus
`.env.oidc`, dazu im selben Prozess einen Login-Anbieter ([oidc-mock](https://github.com/strehk/oidc-mock),
Port 9400, Leute in `oidc-mock.yaml`). Auf seiner Login-Seite eine Person anklicken oder unter „custom
claims“ eine beliebige E-Mail eintragen; `admin@dev.test` ist Global Admin, die
übrigen über die Ansicht „Rollen“ berechtigen.

Die **Demo-Daten** (`scripts/demoData.ts`) sind erfunden: 20 Personen mit Bäumen als Nachnamen und
E-Mails auf `@example.invalid`, drei Orte, drei Gruppen, zwei Busse und drei Tage mit Shuttles. Als
Teammitglied ansehen: mit z. B. `alma.ahorn@example.invalid` anmelden. Wegräumen: die Veranstaltung
unter „Veranstaltungen & Daten“ löschen.

## Prüfen

```bash
bun run check:all     # alles, in einer eigenen Umgebung (ca. 2 Minuten)
bun run check:quick   # nur Typen, Lint und die Selbsttests ohne Server (ca. 15 Sekunden)
bun run lint          # Prettier + ESLint;  bun run format  formatiert
```

`check:all` baut sich eine eigene Umgebung: Postgres als Compose-Projekt `tmk-check`
(Port 5435), oidc-mock (9401), einen Fake-Slack (9402) und die gebaute App (`node build`, Port 8889) mit
Demo-Daten. Dagegen laufen der Login (`check-login`), die Zugriffsregeln (`check-abilities`), der MCP-Server (`check-mcp`) und
die Browser-Tests (`check-ui`, `check-flows`, `check-panels`), „Mein Plan“ ohne Netz (`check-offline`) und die Barrierefreiheit (`check-a11y`: jede Ansicht hell
und dunkel mit axe-core, WCAG 2.1 AA; ernste Verstöße lassen den Check scheitern); danach wird alles abgebaut. `.env` liest es nie – dort
stehen echte Slack-Tokens –, der Dev-Server und seine Daten bleiben unberührt. Mit
`bun run check:all --keep` bleibt die Umgebung zum Nachsehen stehen (Strg+C räumt auf).

Die Browser-Tests brauchen einen Chromium für Playwright:
`bunx playwright-core install chromium-headless-shell` (oder einen eigenen über `CHROMIUM_PATH`).

Einzeln gegen den Dev-Server gehen `check:abilities`, `check:mcp`, `check:ui` und `check:panels`; sie legen eigene
Testdaten an (Jahre 2091/2092) und löschen sie danach. `check:flows` versendet echt und läuft deshalb
nur gegen eine App, die mit dem Fake-Slack spricht (`bun scripts/fakeSlack.ts`, die App mit
`SLACK_API_URL=http://localhost:9402/api/`).

**CI:** Jeder Push führt `check:all` aus (`.github/workflows/publish-image.yml`); das Image entsteht
nur, wenn alles durchläuft. Gepusht wird es erst, wenn es auch startet: `scripts/check-image.sh`
startet das gebaute Image gegen eine leere Postgres und verlangt `/healthz` und Dockers „healthy“
(lokal: `docker build -t tmk . && sh scripts/check-image.sh tmk`). Dependabot schlägt wöchentlich Updates vor (`rumble` bleibt fest auf
0.36.3).

## Handbuch

Das öffentliche Handbuch unter `/hilfe` steht in `docs/handbuch/` (eine Seite je Datei, erste Zeile
`# Titel`); Reihenfolge und welche Ansicht auf welche Seite verweist in `src/lib/handbuch.ts`. Bilder
bindet `![Beschreibung](shot:<id>)` ein. Neu aufnehmen, nach UI-Änderungen:

```sh
bun run check:all --keep      # Terminal 1: Prüf-Umgebung mit Demo-Daten und Fake-Slack
bun run docs:screenshots      # Terminal 2: alle Bilder, hell und dunkel (oder z. B. … lagebild)
```

Nie gegen den Dev-Server: Der liest `.env` mit echten Slack-Tokens, echte Namen kämen ins Bild.
`bun run check:handbuch` prüft Seiten, Links und Bilder.

## Fake-Slack

`scripts/fakeSlack.ts` beantwortet die Slack-Aufrufe der App (`auth.test`, `users.list`,
`chat.postMessage` …) und merkt sich gesendete Nachrichten (`GET /_sent`, `POST /_reset`). Seine
Konten gehören den Demo-Personen: die meisten mit derselben E-Mail, „Kai Kiefer“ nur als ähnlicher Name
„Kalle Kiefer“, die letzten zwei gar nicht.

## Technik

SvelteKit mit einer GraphQL-API unter `/api/graphql` (rumble = Drizzle + Pothos, Zugriffsregeln in
`src/api/rules.ts`), PostgreSQL über Drizzle (Schema `src/api/db/schema.ts`, Migrationen in
`drizzle/`, neue per `bun run db:generate`). Nur Datei-Upload (`/api/import/read`), der xlsx-Export
(`/api/export`), `/healthz` und die MCP-/OAuth-Routen sind normale HTTP-Routen.

`src/routes/[[view=view]]/+page.svelte` wählt nur die Ansicht; die Ansichten selbst liegen in
`src/lib/components/` (z. B. `MyPlan.svelte`, `SlackSend.svelte`, `Lagebild.svelte`).

## KI-Assistenten (MCP)

Der Server liegt in `src/api/mcp/`. Was Nutzende davon sehen, steht in
[Handbuch: KI-Assistenten](handbuch/ki-assistenten.md), die Einrichtung in [betrieb.md](betrieb.md#ki-assistenten-mcp).

- **Tools:** `whoami`, `graphql_query` (nur lesen), `graphql_schema`, `send_day_plans` (Tagesplan per
  Slack; die Texte baut der Server) und je ein Tool pro freigegebener Mutation. Freigegeben wird mit
  `extensions: mcpTool({ … })` am Feld: `textArguments` für Text über Dinge (Titel, Ortsnamen),
  `outward` für alles, was Teammitglieder direkt erreicht: dann legt das Tool nur eine Freigabe an
  (`src/api/mcp/approval.ts`, Tabelle `mcp_approvals`) und antwortet mit dem Link; ausgeführt wird erst,
  wenn die Person sie unter `/freigabe/<id>` mit ihrer eigenen Sitzung freigibt. So hilft es nicht, wenn
  ein Assistent (etwa im „Code Mode“) Vorschau und Bestätigung in einem Skript aufruft. Für neue
  `outward`-Tools in `summarize()` eine lesbare Beschreibung und die Berechtigungsprüfung ergänzen.
  Nie Argumente freigeben, die Namen oder E-Mails tragen.
- **Schwärzung:** `src/api/mcp/redact.ts` arbeitet nach Liste: Ein neues Text-Feld ist geschwärzt, bis
  es dort als sichtbar steht. Filtern und Sortieren nach Personendaten ist gesperrt.
- **Pseudonyme:** Namen werden zu Tier + Pflanze mit denselben Initialen, ausgewählt per HMAC mit
  `AUTH_OIDC_SECRET` (`pseudonym()`); bei Gleichstand im Jahrgang bekommt der jüngere Name (nach id)
  in `aliasesFor()` den nächsten freien Kandidaten, erst wenn keiner frei ist eine Nummer. `src/api/mcp/alias.ts` rechnet sie je Jahrgang, für jeden MCP-Aufruf
  (`locals.mcpAlias`) und für `People.alias` in der App (Personensuche). Ein neues `AUTH_OIDC_SECRET` ändert
  alle Pseudonyme. Sichtbarer Text (Titel, Notizen, Texte im Lagebild) läuft durch `alias.text`, das
  ganze Namen und einzelne Namensteile des Jahrgangs ersetzt.
- **Grenzen:** Jeder Aufruf bekommt eine eigene Kopie des Requests mit Berechtigungen nur für den Jahrgang
  (`narrowAccess` in `src/lib/permissions.ts`); Regeln und Guards greifen dadurch von selbst.

- **Anmeldung:** `src/api/mcp/auth.ts` prüft Tokens von GUARD für `MCP_RESOURCE`; die Verbindung (Person und
  Client) steht in `mcp_connections`. `checkMcpAccess` weist getrennte Assistenten ab.

Lokal ist `MCP_RESOURCE` in `.env.oidc` gesetzt. Der Mock kennt keine Registrierung von Assistenten; die
Prüfskripte holen sich Tokens deshalb direkt (`assistantToken` in `scripts/devSession.ts`).

## Regeln

- **Keine echten Personendaten ins Repository:** keine Namen, E-Mails, Masterplan-Exporte oder
  Datenbank-Dumps. Erlaubt sind nur erfundene Daten wie in `scripts/demoData.ts`
  (`@example.invalid`). Echte Testdaten liegen in `dev/` und sind per `.gitignore` ausgeschlossen.
- **Geschlechtergerechte Sprache** in allen Texten der App: „Fahrer\*in“, „Mitfahrende“.
- **Keine Browser-Dialoge** (`confirm()`, `alert()`): Rückfragen über `confirmDialog`, Meldungen als
  Toast.
- **Nach jedem Schritt:** `bun run check:quick`, vor dem Push `bun run check:all`.
