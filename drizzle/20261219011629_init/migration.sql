CREATE TYPE "event_kind" AS ENUM('konferenz', 'vbt', 'epl');--> statement-breakpoint
CREATE TYPE "project" AS ENUM('dmun', 'munsh', 'munbw');--> statement-breakpoint
CREATE TYPE "scope" AS ENUM('event', 'year', 'project');--> statement-breakpoint
CREATE TYPE "shuttle_detail" AS ENUM('line', 'driver', 'roles', 'all');--> statement-breakpoint
CREATE TYPE "shuttle_message_kind" AS ENUM('trip', 'late_departure', 'late_arrival');--> statement-breakpoint
CREATE TYPE "shuttle_slack" AS ENUM('off', 'test', 'live');--> statement-breakpoint
CREATE TABLE "calendar_links" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "calendar_links_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"person_id" integer NOT NULL UNIQUE,
	"token_hash" text NOT NULL UNIQUE,
	"email" text NOT NULL,
	"created_at" timestamp with time zone DEFAULT now() NOT NULL
);
--> statement-breakpoint
CREATE TABLE "editions" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "editions_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"project" "project" NOT NULL,
	"year" smallint NOT NULL,
	CONSTRAINT "editions_project_year" UNIQUE("project","year"),
	CONSTRAINT "editions_year" CHECK ("year" between 2000 and 2100)
);
--> statement-breakpoint
CREATE TABLE "events" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "events_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"edition_id" integer NOT NULL,
	"kind" "event_kind" NOT NULL,
	"name" text,
	"shuttle_late_minutes" smallint DEFAULT 10 NOT NULL,
	"shuttle_slack" "shuttle_slack" DEFAULT 'off'::"shuttle_slack" NOT NULL,
	"shuttle_slack_lead" smallint DEFAULT 10 NOT NULL,
	"shuttle_alert_channel" text
);
--> statement-breakpoint
CREATE TABLE "group_members" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "group_members_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"group_id" integer NOT NULL,
	"person_id" integer NOT NULL,
	CONSTRAINT "group_members_group_person" UNIQUE("group_id","person_id")
);
--> statement-breakpoint
CREATE TABLE "groups" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "groups_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"event_id" integer NOT NULL,
	"name" text NOT NULL,
	"scope" "scope" DEFAULT 'event'::"scope" NOT NULL,
	CONSTRAINT "groups_event_name" UNIQUE("event_id","name"),
	CONSTRAINT "groups_scope" CHECK ("scope" <> 'project')
);
--> statement-breakpoint
CREATE TABLE "history" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "history_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"edition_id" integer NOT NULL,
	"event_id" integer,
	"kind" text NOT NULL,
	"entity_id" integer NOT NULL,
	"text" text NOT NULL,
	"before" jsonb,
	"by" text,
	"at" timestamp with time zone DEFAULT now() NOT NULL
);
--> statement-breakpoint
CREATE TABLE "locations" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "locations_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"event_id" integer NOT NULL,
	"name" text NOT NULL,
	"scope" "scope" DEFAULT 'event'::"scope" NOT NULL,
	"lat" double precision,
	"lng" double precision,
	"address" text,
	"parent_id" integer
);
--> statement-breakpoint
CREATE TABLE "mcp_approvals" (
	"id" uuid PRIMARY KEY DEFAULT gen_random_uuid(),
	"event_id" integer NOT NULL,
	"email" text NOT NULL,
	"client" text NOT NULL,
	"tool" text NOT NULL,
	"arguments" jsonb NOT NULL,
	"summary" text NOT NULL,
	"person_ids" integer[],
	"created_at" timestamp with time zone DEFAULT now() NOT NULL,
	"expires_at" timestamp with time zone NOT NULL,
	"decision" text,
	"decided_at" timestamp with time zone,
	"result" jsonb
);
--> statement-breakpoint
CREATE TABLE "mcp_calls" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "mcp_calls_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"edition_id" integer NOT NULL,
	"event_id" integer,
	"email" text NOT NULL,
	"client" text NOT NULL,
	"tool" text NOT NULL,
	"arguments" jsonb NOT NULL,
	"outcome" text NOT NULL,
	"message" text,
	"at" timestamp with time zone DEFAULT now() NOT NULL
);
--> statement-breakpoint
CREATE TABLE "mcp_clients" (
	"id" text PRIMARY KEY,
	"name" text NOT NULL,
	"redirect_uris" text[] NOT NULL,
	"created_at" timestamp with time zone DEFAULT now() NOT NULL
);
--> statement-breakpoint
CREATE TABLE "mcp_grants" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "mcp_grants_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"client_id" text NOT NULL,
	"email" text NOT NULL,
	"refresh_hash" text NOT NULL UNIQUE,
	"created_at" timestamp with time zone DEFAULT now() NOT NULL,
	"last_used_at" timestamp with time zone DEFAULT now() NOT NULL,
	"expires_at" timestamp with time zone NOT NULL,
	CONSTRAINT "mcp_grants_email_lowercase" CHECK ("email" = lower("email"))
);
--> statement-breakpoint
CREATE TABLE "muted_warnings" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "muted_warnings_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"event_id" integer NOT NULL,
	"key" text NOT NULL,
	"muted_by" text,
	"muted_at" timestamp with time zone DEFAULT now() NOT NULL,
	CONSTRAINT "muted_warnings_event_key" UNIQUE("event_id","key")
);
--> statement-breakpoint
CREATE TABLE "people" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "people_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"edition_id" integer NOT NULL,
	"name" text NOT NULL,
	"email" text,
	"presences" jsonb DEFAULT '{}' NOT NULL,
	"no_driving" boolean DEFAULT false NOT NULL,
	"slack_id" text,
	"slack_workspace" text,
	CONSTRAINT "people_edition_name" UNIQUE("edition_id","name"),
	CONSTRAINT "people_edition_email" UNIQUE("edition_id","email"),
	CONSTRAINT "people_email_lowercase" CHECK ("email" = lower("email"))
);
--> statement-breakpoint
CREATE TABLE "person_day_starts" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "person_day_starts_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"person_id" integer NOT NULL,
	"day_id" integer NOT NULL,
	"location_id" integer NOT NULL,
	CONSTRAINT "person_day_starts_person_day" UNIQUE("person_id","day_id")
);
--> statement-breakpoint
CREATE TABLE "role_assignments" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "role_assignments_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"email" text NOT NULL,
	"role_id" integer NOT NULL,
	"edition_id" integer,
	CONSTRAINT "role_assignments_unique" UNIQUE NULLS NOT DISTINCT("email","role_id","edition_id"),
	CONSTRAINT "role_assignments_email_lowercase" CHECK ("email" = lower("email"))
);
--> statement-breakpoint
CREATE TABLE "roles" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "roles_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"name" text NOT NULL CONSTRAINT "roles_name" UNIQUE,
	"permissions" text[] DEFAULT '{}'::text[] NOT NULL
);
--> statement-breakpoint
CREATE TABLE "schedule_assignments" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "schedule_assignments_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"item_id" integer NOT NULL,
	"person_id" integer NOT NULL,
	"driver" boolean DEFAULT false NOT NULL,
	"missed" boolean DEFAULT false NOT NULL,
	"added_live" boolean DEFAULT false NOT NULL,
	CONSTRAINT "schedule_assignments_item_person" UNIQUE("item_id","person_id")
);
--> statement-breakpoint
CREATE TABLE "schedule_days" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "schedule_days_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"event_id" integer NOT NULL,
	"label" text NOT NULL,
	"date" date,
	"sort_order" integer DEFAULT 0 NOT NULL,
	"planning" boolean DEFAULT false NOT NULL,
	CONSTRAINT "schedule_days_id_event" UNIQUE("id","event_id")
);
--> statement-breakpoint
CREATE TABLE "schedule_items" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "schedule_items_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"day_id" integer NOT NULL,
	"event_id" integer NOT NULL,
	"time" time(0),
	"end_time" time(0),
	"time_note" text,
	"title" text NOT NULL,
	"location_id" integer,
	"from_location_id" integer,
	"vehicle_id" integer,
	"split_id" integer,
	"shuttle_detail" "shuttle_detail" DEFAULT 'all'::"shuttle_detail" NOT NULL,
	"departed_at" timestamp with time zone,
	"departed_by" text,
	"arrived_at" timestamp with time zone,
	"arrived_by" text,
	"delay_minutes" smallint DEFAULT 0 NOT NULL,
	"updated_at" timestamp with time zone,
	"updated_by" text,
	"team_info" boolean DEFAULT false NOT NULL,
	"info" boolean DEFAULT false NOT NULL,
	"sort_order" integer DEFAULT 0 NOT NULL
);
--> statement-breakpoint
CREATE TABLE "sent_plans" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "sent_plans_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"person_id" integer NOT NULL,
	"day_id" integer NOT NULL,
	"test" boolean NOT NULL,
	"rows" jsonb NOT NULL,
	"sent_at" timestamp with time zone DEFAULT now() NOT NULL,
	CONSTRAINT "sent_plans_person_day_test" UNIQUE("person_id","day_id","test")
);
--> statement-breakpoint
CREATE TABLE "shuttle_alerts" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "shuttle_alerts_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"event_id" integer NOT NULL,
	"key" text NOT NULL,
	CONSTRAINT "shuttle_alerts_event_key" UNIQUE("event_id","key")
);
--> statement-breakpoint
CREATE TABLE "shuttle_messages" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "shuttle_messages_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"item_id" integer NOT NULL,
	"person_id" integer,
	"kind" "shuttle_message_kind" NOT NULL,
	"workspace" text NOT NULL,
	"channel" text,
	"ts" text,
	"content" text,
	"created_at" timestamp with time zone DEFAULT now() NOT NULL,
	CONSTRAINT "shuttle_messages_item_person_kind" UNIQUE NULLS NOT DISTINCT("item_id","person_id","kind")
);
--> statement-breakpoint
CREATE TABLE "trash" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "trash_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"edition_id" integer NOT NULL,
	"event_id" integer,
	"kind" text NOT NULL,
	"entity_id" integer NOT NULL,
	"label" text NOT NULL,
	"data" jsonb NOT NULL,
	"deleted_by" text,
	"deleted_at" timestamp with time zone DEFAULT now() NOT NULL
);
--> statement-breakpoint
CREATE TABLE "vehicles" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "vehicles_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"event_id" integer NOT NULL,
	"name" text NOT NULL,
	"seats" smallint NOT NULL,
	"plate" text,
	"available_from" text,
	"available_until" text,
	CONSTRAINT "vehicles_seats" CHECK ("seats" between 1 and 99),
	CONSTRAINT "vehicles_available" CHECK ("available_from" is null or "available_until" is null or "available_from" < "available_until")
);
--> statement-breakpoint
CREATE INDEX "events_edition" ON "events" ("edition_id");--> statement-breakpoint
CREATE INDEX "group_members_person" ON "group_members" ("person_id");--> statement-breakpoint
CREATE INDEX "history_entity" ON "history" ("kind","entity_id","at");--> statement-breakpoint
CREATE INDEX "locations_event" ON "locations" ("event_id");--> statement-breakpoint
CREATE INDEX "locations_parent" ON "locations" ("parent_id");--> statement-breakpoint
CREATE INDEX "mcp_calls_edition_at" ON "mcp_calls" ("edition_id","at");--> statement-breakpoint
CREATE INDEX "mcp_grants_email" ON "mcp_grants" ("email");--> statement-breakpoint
CREATE INDEX "people_email" ON "people" ("email");--> statement-breakpoint
CREATE INDEX "person_day_starts_day" ON "person_day_starts" ("day_id");--> statement-breakpoint
CREATE INDEX "role_assignments_email" ON "role_assignments" ("email");--> statement-breakpoint
CREATE INDEX "schedule_assignments_person" ON "schedule_assignments" ("person_id");--> statement-breakpoint
CREATE INDEX "schedule_items_day" ON "schedule_items" ("day_id");--> statement-breakpoint
CREATE INDEX "schedule_items_event" ON "schedule_items" ("event_id");--> statement-breakpoint
CREATE INDEX "sent_plans_day" ON "sent_plans" ("day_id");--> statement-breakpoint
CREATE INDEX "shuttle_messages_created" ON "shuttle_messages" ("created_at");--> statement-breakpoint
CREATE INDEX "trash_edition" ON "trash" ("edition_id","deleted_at");--> statement-breakpoint
CREATE INDEX "vehicles_event" ON "vehicles" ("event_id");--> statement-breakpoint
ALTER TABLE "calendar_links" ADD CONSTRAINT "calendar_links_person_id_people_id_fkey" FOREIGN KEY ("person_id") REFERENCES "people"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "events" ADD CONSTRAINT "events_edition_id_editions_id_fkey" FOREIGN KEY ("edition_id") REFERENCES "editions"("id") ON DELETE RESTRICT;--> statement-breakpoint
ALTER TABLE "group_members" ADD CONSTRAINT "group_members_group_id_groups_id_fkey" FOREIGN KEY ("group_id") REFERENCES "groups"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "group_members" ADD CONSTRAINT "group_members_person_id_people_id_fkey" FOREIGN KEY ("person_id") REFERENCES "people"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "groups" ADD CONSTRAINT "groups_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "history" ADD CONSTRAINT "history_edition_id_editions_id_fkey" FOREIGN KEY ("edition_id") REFERENCES "editions"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "history" ADD CONSTRAINT "history_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "locations" ADD CONSTRAINT "locations_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "locations" ADD CONSTRAINT "locations_parent_id_locations_id_fkey" FOREIGN KEY ("parent_id") REFERENCES "locations"("id") ON DELETE SET NULL;--> statement-breakpoint
ALTER TABLE "mcp_approvals" ADD CONSTRAINT "mcp_approvals_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "mcp_calls" ADD CONSTRAINT "mcp_calls_edition_id_editions_id_fkey" FOREIGN KEY ("edition_id") REFERENCES "editions"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "mcp_grants" ADD CONSTRAINT "mcp_grants_client_id_mcp_clients_id_fkey" FOREIGN KEY ("client_id") REFERENCES "mcp_clients"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "muted_warnings" ADD CONSTRAINT "muted_warnings_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "people" ADD CONSTRAINT "people_edition_id_editions_id_fkey" FOREIGN KEY ("edition_id") REFERENCES "editions"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "person_day_starts" ADD CONSTRAINT "person_day_starts_person_id_people_id_fkey" FOREIGN KEY ("person_id") REFERENCES "people"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "person_day_starts" ADD CONSTRAINT "person_day_starts_day_id_schedule_days_id_fkey" FOREIGN KEY ("day_id") REFERENCES "schedule_days"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "person_day_starts" ADD CONSTRAINT "person_day_starts_location_id_locations_id_fkey" FOREIGN KEY ("location_id") REFERENCES "locations"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "role_assignments" ADD CONSTRAINT "role_assignments_role_id_roles_id_fkey" FOREIGN KEY ("role_id") REFERENCES "roles"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "role_assignments" ADD CONSTRAINT "role_assignments_edition_id_editions_id_fkey" FOREIGN KEY ("edition_id") REFERENCES "editions"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "schedule_assignments" ADD CONSTRAINT "schedule_assignments_item_id_schedule_items_id_fkey" FOREIGN KEY ("item_id") REFERENCES "schedule_items"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "schedule_assignments" ADD CONSTRAINT "schedule_assignments_person_id_people_id_fkey" FOREIGN KEY ("person_id") REFERENCES "people"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "schedule_days" ADD CONSTRAINT "schedule_days_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "schedule_items" ADD CONSTRAINT "schedule_items_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "schedule_items" ADD CONSTRAINT "schedule_items_location_id_locations_id_fkey" FOREIGN KEY ("location_id") REFERENCES "locations"("id") ON DELETE SET NULL;--> statement-breakpoint
ALTER TABLE "schedule_items" ADD CONSTRAINT "schedule_items_from_location_id_locations_id_fkey" FOREIGN KEY ("from_location_id") REFERENCES "locations"("id") ON DELETE SET NULL;--> statement-breakpoint
ALTER TABLE "schedule_items" ADD CONSTRAINT "schedule_items_vehicle_id_vehicles_id_fkey" FOREIGN KEY ("vehicle_id") REFERENCES "vehicles"("id") ON DELETE SET NULL;--> statement-breakpoint
ALTER TABLE "schedule_items" ADD CONSTRAINT "schedule_items_day" FOREIGN KEY ("day_id","event_id") REFERENCES "schedule_days"("id","event_id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "sent_plans" ADD CONSTRAINT "sent_plans_person_id_people_id_fkey" FOREIGN KEY ("person_id") REFERENCES "people"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "sent_plans" ADD CONSTRAINT "sent_plans_day_id_schedule_days_id_fkey" FOREIGN KEY ("day_id") REFERENCES "schedule_days"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "shuttle_alerts" ADD CONSTRAINT "shuttle_alerts_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "shuttle_messages" ADD CONSTRAINT "shuttle_messages_item_id_schedule_items_id_fkey" FOREIGN KEY ("item_id") REFERENCES "schedule_items"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "shuttle_messages" ADD CONSTRAINT "shuttle_messages_person_id_people_id_fkey" FOREIGN KEY ("person_id") REFERENCES "people"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "trash" ADD CONSTRAINT "trash_edition_id_editions_id_fkey" FOREIGN KEY ("edition_id") REFERENCES "editions"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "trash" ADD CONSTRAINT "trash_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "vehicles" ADD CONSTRAINT "vehicles_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;