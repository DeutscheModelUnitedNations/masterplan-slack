import { defineEnvVars } from '@sveltejs/kit/env';

// Alle Umgebungsvariablen der App (Bedeutung: docs/betrieb.md). Gelesen beim Start, nicht beim Build.
// Keine ist Pflicht: Was fehlt, meldet die Stelle, die sie braucht. Leer zählt wie nicht gesetzt.
const optional = { schema: (value: string | undefined) => value || undefined };

export const variables = defineEnvVars({
	DATABASE_URL: optional,
	ADMIN_EMAILS: optional,
	ORIGIN: optional,

	AUTH_OIDC_ISSUER: optional,
	AUTH_OIDC_ID: optional,
	AUTH_OIDC_SECRET: optional,
	AUTH_OIDC_RESOURCE: optional,
	// Zugang zur Management-API von Logto, nur für „Als diese Person anmelden“
	AUTH_OIDC_M2M_ID: optional,
	AUTH_OIDC_M2M_SECRET: optional,
	AUTH_OIDC_M2M_RESOURCE: optional,

	MCP_RESOURCE: optional,

	GOOGLEAUTH_EMAIL: optional,
	GOOGLEAUTH_SECRET: optional,

	// Je Slack-Workspace (services/slack.ts, ENV_SUFFIX)
	SLACK_TOKEN_MUNBW: optional,
	SLACK_TOKEN_MUNSH: optional,
	SLACK_TOKEN_DMUN: optional,
	SLACK_SIGNING_SECRET_MUNBW: optional,
	SLACK_SIGNING_SECRET_MUNSH: optional,
	SLACK_SIGNING_SECRET_DMUN: optional,
	SLACK_APP_TOKEN_MUNBW: optional,
	SLACK_APP_TOKEN_MUNSH: optional,
	SLACK_APP_TOKEN_DMUN: optional,
	TEST_CHANNEL_MUNBW: optional,
	TEST_CHANNEL_MUNSH: optional,
	TEST_CHANNEL_DMUN: optional,
	// Nur für Tests gegen einen nachgebauten Slack-Server
	SLACK_API_URL: optional
});
