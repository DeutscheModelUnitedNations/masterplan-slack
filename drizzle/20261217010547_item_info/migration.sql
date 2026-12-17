ALTER TABLE "schedule_items" ADD COLUMN "info" boolean DEFAULT false NOT NULL;--> statement-breakpoint
-- Bisher stand „*“ vor dem Titel für „nur zur Info“.
UPDATE "schedule_items" SET "info" = true, "title" = regexp_replace("title", '^\*+\s*', '') WHERE "title" ~ '^\*+\s*\S' AND "from_location_id" IS NULL;
