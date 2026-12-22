# MCP server

**MCP server (`src/api/mcp/`, `/mcp`):** for AI assistants; `docs/entwicklung.md` „KI-Assistenten (MCP)“.
`oauth.ts` makes TMK-Bot its own OAuth server on top of the normal OIDC login (`MCP_SECRET` signs the
access JWTs; unset = off). `server.ts` checks `ai.use` per call and sets `event.locals.access` to
`narrowAccess(…)` for the event's edition, so rules and guards confine everything; every call goes
to `mcp_calls`. Reads go through `graphql.ts` (in-process yoga) and `redact.ts` (fail-closed: add new
visible text fields there). A mutation becomes a tool only with `extensions: mcpTool({...})`
(`textArguments` for text about things, `outward` for anything reaching participants: the tool only
creates an approval in `approval.ts` that the user grants at `/freigabe/<id>` in their own session,
never via the assistant); never opt in arguments
that carry names or emails.
