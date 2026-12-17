ALTER TABLE "people" ALTER COLUMN "presences" SET DEFAULT '{}';--> statement-breakpoint
-- Bisher galt die Anwesenheit für den ganzen Jahrgang: in jede seiner Veranstaltungen übernehmen.
UPDATE "people" SET "presences" = CASE WHEN "presences" = '[]'::jsonb THEN '{}'::jsonb ELSE coalesce((SELECT jsonb_object_agg("events"."id"::text, "people"."presences") FROM "events" WHERE "events"."edition_id" = "people"."edition_id"), '{}'::jsonb) END WHERE jsonb_typeof("presences") = 'array';
