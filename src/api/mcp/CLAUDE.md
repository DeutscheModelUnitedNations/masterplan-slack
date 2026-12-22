# MCP server

**MCP server (`src/api/mcp/`, `/mcp`):** for AI assistants; `docs/entwicklung.md` „KI-Assistenten (MCP)“.
`auth.ts` verifies GUARD's access tokens for the API resource `MCP_RESOURCE` (unset = off), maps the
account to the email remembered at login (`accounts`) and refuses connections the user cut (`mcp_connections`). `server.ts` checks `ai.use` per call and sets `event.locals.access` to
`narrowAccess(…)` for the event's edition, so rules and guards confine everything; every call goes
to `mcp_calls`. Reads go through `graphql.ts` (in-process yoga) and `redact.ts` (fail-closed: add new
visible text fields there). A mutation becomes a tool only with `extensions: mcpTool({...})`
(`textArguments` for text about things, `outward` for anything reaching participants: the tool only
creates an approval in `approval.ts` that the user grants at `/freigabe/<id>` in their own session,
never via the assistant); never opt in arguments
that carry names or emails.
