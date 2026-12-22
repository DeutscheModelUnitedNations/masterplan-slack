CREATE TABLE "accounts" (
	"sub" text PRIMARY KEY,
	"email" text NOT NULL UNIQUE,
	"seen_at" timestamp with time zone DEFAULT now() NOT NULL,
	CONSTRAINT "accounts_email_lowercase" CHECK ("email" = lower("email"))
);
--> statement-breakpoint
CREATE TABLE "mcp_connections" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "mcp_connections_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"email" text NOT NULL,
	"client_id" text NOT NULL,
	"name" text NOT NULL,
	"blocked" boolean DEFAULT false NOT NULL,
	"created_at" timestamp with time zone DEFAULT now() NOT NULL,
	"last_used_at" timestamp with time zone DEFAULT now() NOT NULL,
	CONSTRAINT "mcp_connections_unique" UNIQUE("email","client_id"),
	CONSTRAINT "mcp_connections_email_lowercase" CHECK ("email" = lower("email"))
);
--> statement-breakpoint
ALTER TABLE "mcp_grants" DROP CONSTRAINT "mcp_grants_client_id_mcp_clients_id_fkey";--> statement-breakpoint
DROP TABLE "mcp_clients";--> statement-breakpoint
DROP TABLE "mcp_grants";