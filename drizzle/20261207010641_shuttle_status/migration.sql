ALTER TABLE "events" ADD COLUMN "shuttle_late_minutes" smallint DEFAULT 10 NOT NULL;--> statement-breakpoint
ALTER TABLE "schedule_assignments" ADD COLUMN "missed" boolean DEFAULT false NOT NULL;--> statement-breakpoint
ALTER TABLE "schedule_items" ADD COLUMN "departed_at" timestamp with time zone;--> statement-breakpoint
ALTER TABLE "schedule_items" ADD COLUMN "departed_by" text;--> statement-breakpoint
ALTER TABLE "schedule_items" ADD COLUMN "arrived_at" timestamp with time zone;--> statement-breakpoint
ALTER TABLE "schedule_items" ADD COLUMN "arrived_by" text;