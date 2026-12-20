# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this app does

TMK-Bot: a SvelteKit app for DMUN e.V. that turns a centrally maintained conference
**schedule** into a per-person excerpt and sends it as a Slack DM. Staff manage
people, days, schedule items, locations and groups; the app fuzzy-matches each
person to a Slack user and sends messages in one batch. Access is role-based per
edition (see Auth below); users without a role only see their own read-only schedule
("Mein Plan"). The whole masterplan can be imported/exported as `.xlsx` (same sheet
layout as the old Google Sheets). Product details (matching thresholds, roles, env
vars, Slack scopes) are in German in `docs/` (`handbuch/` the public user manual, `betrieb.md` configuration and
deployment, `entwicklung.md` checks and conventions) — read them before changing auth,
matching or the send flow.

The original R/Shiny app was removed; `src/lib/matching.ts` (Jaro-Winkler name matching,
covered by `scripts/check-matching.ts`) and the docs are now the reference.

## Commands

Package manager: **bun**.

- `bun run dev:oidc` — starts Postgres (port 5434) and a mock OIDC provider (port 9400,
  login page `dev/mock-oidc-login.html`) from `docker-compose.dev.yaml`, runs migrations,
  then `vite dev --mode oidc` on port 8888 with `.env.oidc`; `admin@dev.test` is Global Admin
- `bun run db:seed:demo` — invented demo edition DMUN 2089 (`scripts/demoData.ts`) via the API
- `bun run build` / `bun run preview`
- `bun run check:all` — everything (what CI runs): svelte-check, lint, self-checks, then a
  throwaway Postgres + mock OIDC (compose project `tmk-check`, 5435/9401), a fake Slack (9402)
  and the production build on 8889 with demo data, and the server/browser checks against it;
  never reads `.env` (real Slack tokens). `--keep` leaves it running. `bun run check:quick` —
  only the parts without a server
- `bun run check` — svelte-kit sync + svelte-check; `bun run lint` — Prettier + ESLint;
  `bun run format` — Prettier
- `bun run check:abilities` — logs in via the mock and checks the access rules against the
  running dev server (builds and removes its own fixtures in year 2091)
- `node --experimental-strip-types scripts/check-permissions.ts` — permission-implication self-check
- `bun run check:mcp` — MCP server against the running dev server (sign-in, edition boundary,
  redaction, approvals; fixtures in year 2092); `bun run check:redact` — redaction self-check
- `bun run check:a11y` — axe-core (WCAG 2.1 AA) over every view, light and dark, needs the demo data
- `bun run db:generate` — new Drizzle migration after editing `src/api/db/schema.ts`
- No test framework: checks are plain scripts in `scripts/` (assert-based or a `check()` helper).
- `scripts/check-flows.ts` sends for real: it refuses to run unless the app talks to the fake
  Slack (`scripts/fakeSlack.ts` via `SLACK_API_URL`).

## Architecture

**Stack:** SvelteKit 2 / Svelte 5 (runes forced via `vite.config.ts`), Tailwind 4 +
daisyUI, PostgreSQL via Drizzle (1.0 rc, relational queries v2), GraphQL via **rumble**
(Drizzle + Pothos, pinned to 0.36.3) served by graphql-yoga at `/api/graphql`, urql
client, Auth.js, `@slack/web-api`, `exceljs`, Leaflet, adapter-node (Dockerfile).
Alias `$api` = `src/api`.

**Data model:** `editions` (project + year, unique) → `events` (kind
konferenz/vbt/epl, optional name). Project is `dmun | munsh | munbw` ("Projekt", formerly
"Brand"). People belong to an edition (shared by VBT/Konferenz/EPL of one year);
days/items, locations and groups belong to an event. Groups and locations have a
`scope` (`event` | `year` | `project`, project only for locations). Item times are
`time` columns plus a free-text `time_note`. Emails are stored lowercase. Changing an
event's project/year is only allowed while it is the only event in its edition.
Deleting an item, person, location or group goes through `services/trash.ts` (snapshot with its
links in `trash` for 30 days, restorable under the old id) and every change of those four writes a
line to `history`: new delete/update paths for them must call `trash*`/`record` too.
Schema: `src/api/db/schema.ts`, relations `relations.ts`, migrations in `drizzle/`
(applied by `migrate.ts`; `seed.ts` creates start roles if none exist). Join tables have
an `id` column because rumble needs single-column primary keys.

**API layout (`src/api`):**

- `rumble.ts` — rumble instance; `context.ts` — per-request `{ email, access, reach(perm) }`
- `rules.ts` — all read/update/delete abilities (rumble `abilityBuilder`)
- `handlers/*.ts` — queries/mutations per area (event, schedule, places, roles, slack,
  plan); `objects.ts` registers every table (rumble requires all related tables);
  `register.ts` imports them and, in dev/build, regenerates the typed client into
  `src/lib/api/rumbleClient` on the first `/api/graphql` request after a restart
- `services/*.ts` — business logic and validation (handlers stay thin); `guard.ts` has
  `requirePermission` / `requireOn` / `requireSomewhere` / `requireSameEvent`
- `yoga.ts` — turns SvelteKit `error()` into GraphQL error messages
- Remaining REST routes: `api/import/read` (file upload → raw cells) and `api/export` (xlsx).

Gotchas: rumble's `filter().merge(...)` drops `orderBy` — pass `orderBy` next to the
filter. Editing `src/api/**` restarts the dev server (vite plugin). The urql client uses
a date exchange that turns date strings (also inside JSON scalars) into `Date` objects;
normalise with `isoDate()` from `src/lib/api/schedule.ts`.

**Client:** `src/lib/api/client.ts` (urql, network-only), `call.ts` (`errorMessage`,
`act`), `schedule.ts` / `places.ts` loaders. `src/routes/[[view=view]]/+page.svelte` is
the single-page UI (view in the URL path, event in `?event=<id>`), composed from
`src/lib/components/`; views shown are derived from permissions for the selected event.

**Login:** OIDC only, via Auth.js (`src/api/services/auth.ts`; `AUTH_PROVIDER=oidc|google`).
`hooks.server.ts` loads `locals.access` (`services/access.ts`): `globalAdmin` (email in
`ADMIN_EMAILS`) plus role permissions per event. Catalog, `can()` and implications
(`.edit` ⇒ `.read`, `send_live` ⇒ `send_test`) live in `src/lib/permissions.ts`. Roles are
assigned by email per edition (NULL = all events); nobody can grant a permission they
lack in that scope.

**"Mein Plan":** `mySchedule` matches people only by exactly stored email (no guessing
via `v.nachname@dmun.de`, which would leak schedules across years).

**Slack:** three workspaces (`MUNBW`, `MUN-SH`, `DMUN`), tokens/test channels from env
(`SLACK_TOKEN_<SUFFIX>`, `TEST_CHANNEL_<SUFFIX>`, `MUN-SH` → `MUNSH`). The workspace
follows the event's project per request (manual override is passed as a parameter).
Sending defaults to the test channel; live send needs `slack.send_live`.

**MCP server (`src/api/mcp/`, `/mcp`):** for AI assistants; `docs/entwicklung.md` „KI-Assistenten (MCP)“.
`oauth.ts` makes TMK-Bot its own OAuth server on top of the Auth.js login (`MCP_SECRET` signs the
access JWTs; unset = off). `server.ts` checks `ai.use` per call and sets `event.locals.access` to
`narrowAccess(…)` for the event's edition, so rules and guards confine everything; every call goes
to `mcp_calls`. Reads go through `graphql.ts` (in-process yoga) and `redact.ts` (fail-closed: add new
visible text fields there). A mutation becomes a tool only with `extensions: mcpTool({...})`
(`textArguments` for text about things, `outward` for anything reaching participants: the tool only
creates an approval in `approval.ts` that the user grants at `/freigabe/<id>` in their own session,
never via the assistant); never opt in arguments
that carry names or emails.

**Handbuch (`/hilfe`, public):** pages in `docs/handbuch/*.md` (first line `# Title`), order and
view → page map in `src/lib/handbuch.ts`, rendered by `src/routes/hilfe/[[seite]]`. `![…](shot:<id>)`
shows `static/handbuch/{light,dark}/<id>.jpg`, made by `bun run docs:screenshots` (shot list in
`scripts/docs-screenshots.ts`; only against `check:all --keep`, never the dev server: real Slack names).
`check:handbuch` (in `check:quick`) fails on missing pages, links or shots. A feature change updates
its handbook page; a UI change re-runs the screenshots.

**Before committing a change to anything visible** (a component in `src/lib/components/`, a route, a
label, a placeholder, or an API field the UI shows): find the shots that show it in the shot list
of `scripts/docs-screenshots.ts` (by `view`, and `steps` for panels and dialogs) and re-take only
those: `bun run check:all --keep` in the background, then `bun run docs:screenshots <id> …`, stop the
environment with SIGINT (Ctrl+C) so it cleans up. Look at the new images before committing them (demo
names only), and commit them with the change. Nothing checks this automatically: CI only notices
missing images, not outdated ones.

**Theme:** `src/app.css` loads DMUN daisyUI themes from
`@deutschemodelunitednations/corporate-identity` and swaps `--color-accent` per
`data-project` on `<html>`.

**Upload size:** Dockerfile sets `BODY_SIZE_LIMIT=10M`.
