CREATE TYPE "shuttle_message_kind" AS ENUM('trip', 'late_departure', 'late_arrival');--> statement-breakpoint
CREATE TYPE "shuttle_slack" AS ENUM('off', 'test', 'live');--> statement-breakpoint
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
ALTER TABLE "events" ADD COLUMN "shuttle_slack" "shuttle_slack" DEFAULT 'off'::"shuttle_slack" NOT NULL;--> statement-breakpoint
ALTER TABLE "events" ADD COLUMN "shuttle_slack_lead" smallint DEFAULT 10 NOT NULL;--> statement-breakpoint
CREATE INDEX "shuttle_messages_created" ON "shuttle_messages" ("created_at");--> statement-breakpoint
ALTER TABLE "shuttle_messages" ADD CONSTRAINT "shuttle_messages_item_id_schedule_items_id_fkey" FOREIGN KEY ("item_id") REFERENCES "schedule_items"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "shuttle_messages" ADD CONSTRAINT "shuttle_messages_person_id_people_id_fkey" FOREIGN KEY ("person_id") REFERENCES "people"("id") ON DELETE CASCADE;