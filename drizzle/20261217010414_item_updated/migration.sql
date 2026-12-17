ALTER TABLE "schedule_items" ADD COLUMN "updated_at" timestamp with time zone;--> statement-breakpoint
ALTER TABLE "schedule_items" ADD COLUMN "updated_by" text;