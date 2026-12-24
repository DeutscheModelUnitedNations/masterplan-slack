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

## Schnellstart

**Ausprobieren und entwickeln** (braucht Bun und Docker):

```bash
bun install
bun run dev:oidc       # Postgres + Mock-Login + App auf http://localhost:8888
bun run db:seed:demo   # Demo-Veranstaltung mit erfundenen Daten
```

Anmelden als `admin@dev.test` (Global Admin).

**Betreiben:**

```bash
cp .env.example .env   # ausfüllen
docker compose up --build
```

## Dokumentation

- [Handbuch](docs/handbuch/einstieg.md) – alle Funktionen mit Bildern, in der App unter `/hilfe`
- [Betrieb](docs/betrieb.md) – Konfiguration, Slack-App, Deployment, Gesundheitsprüfung
- [Entwicklung](docs/entwicklung.md) – lokal arbeiten, Prüfungen, Demo-Daten, KI-Schnittstelle, Regeln
- [`CLAUDE.md`](CLAUDE.md) – Architektur im Überblick (englisch)

---

_Ursprünglich als R-/Shiny-Anwendung von Maximilian Ilzhöfer für DMUN e.V.,
seither auf SvelteKit/PostgreSQL portiert._
