CREATE TYPE "event_kind" AS ENUM('konferenz', 'vbt', 'epl');--> statement-breakpoint
CREATE TYPE "project" AS ENUM('dmun', 'munsh', 'munbw');--> statement-breakpoint
CREATE TYPE "scope" AS ENUM('event', 'year', 'project');--> statement-breakpoint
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
	"name" text
);
--> statement-breakpoint
CREATE TABLE "group_members" (
	"group_id" integer,
	"person_id" integer,
	CONSTRAINT "group_members_pkey" PRIMARY KEY("group_id","person_id")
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
CREATE TABLE "locations" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "locations_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"event_id" integer NOT NULL,
	"name" text NOT NULL,
	"scope" "scope" DEFAULT 'event'::"scope" NOT NULL,
	"lat" double precision,
	"lng" double precision
);
--> statement-breakpoint
CREATE TABLE "people" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "people_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"edition_id" integer NOT NULL,
	"name" text NOT NULL,
	"email" text,
	CONSTRAINT "people_edition_name" UNIQUE("edition_id","name"),
	CONSTRAINT "people_edition_email" UNIQUE("edition_id","email"),
	CONSTRAINT "people_email_lowercase" CHECK ("email" = lower("email"))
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
	"item_id" integer,
	"person_id" integer,
	CONSTRAINT "schedule_assignments_pkey" PRIMARY KEY("item_id","person_id")
);
--> statement-breakpoint
CREATE TABLE "schedule_days" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "schedule_days_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"event_id" integer NOT NULL,
	"label" text NOT NULL,
	"date" date,
	"sort_order" integer DEFAULT 0 NOT NULL,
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
	"team_info" boolean DEFAULT false NOT NULL,
	"sort_order" integer DEFAULT 0 NOT NULL
);
--> statement-breakpoint
CREATE INDEX "events_edition" ON "events" ("edition_id");--> statement-breakpoint
CREATE INDEX "group_members_person" ON "group_members" ("person_id");--> statement-breakpoint
CREATE INDEX "locations_event" ON "locations" ("event_id");--> statement-breakpoint
CREATE INDEX "people_email" ON "people" ("email");--> statement-breakpoint
CREATE INDEX "role_assignments_email" ON "role_assignments" ("email");--> statement-breakpoint
CREATE INDEX "schedule_assignments_person" ON "schedule_assignments" ("person_id");--> statement-breakpoint
CREATE INDEX "schedule_items_day" ON "schedule_items" ("day_id");--> statement-breakpoint
CREATE INDEX "schedule_items_event" ON "schedule_items" ("event_id");--> statement-breakpoint
ALTER TABLE "events" ADD CONSTRAINT "events_edition_id_editions_id_fkey" FOREIGN KEY ("edition_id") REFERENCES "editions"("id") ON DELETE RESTRICT;--> statement-breakpoint
ALTER TABLE "group_members" ADD CONSTRAINT "group_members_group_id_groups_id_fkey" FOREIGN KEY ("group_id") REFERENCES "groups"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "group_members" ADD CONSTRAINT "group_members_person_id_people_id_fkey" FOREIGN KEY ("person_id") REFERENCES "people"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "groups" ADD CONSTRAINT "groups_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "locations" ADD CONSTRAINT "locations_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "people" ADD CONSTRAINT "people_edition_id_editions_id_fkey" FOREIGN KEY ("edition_id") REFERENCES "editions"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "role_assignments" ADD CONSTRAINT "role_assignments_role_id_roles_id_fkey" FOREIGN KEY ("role_id") REFERENCES "roles"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "role_assignments" ADD CONSTRAINT "role_assignments_edition_id_editions_id_fkey" FOREIGN KEY ("edition_id") REFERENCES "editions"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "schedule_assignments" ADD CONSTRAINT "schedule_assignments_item_id_schedule_items_id_fkey" FOREIGN KEY ("item_id") REFERENCES "schedule_items"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "schedule_assignments" ADD CONSTRAINT "schedule_assignments_person_id_people_id_fkey" FOREIGN KEY ("person_id") REFERENCES "people"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "schedule_days" ADD CONSTRAINT "schedule_days_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "schedule_items" ADD CONSTRAINT "schedule_items_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "schedule_items" ADD CONSTRAINT "schedule_items_location_id_locations_id_fkey" FOREIGN KEY ("location_id") REFERENCES "locations"("id") ON DELETE SET NULL;--> statement-breakpoint
ALTER TABLE "schedule_items" ADD CONSTRAINT "schedule_items_day" FOREIGN KEY ("day_id","event_id") REFERENCES "schedule_days"("id","event_id") ON DELETE CASCADE;