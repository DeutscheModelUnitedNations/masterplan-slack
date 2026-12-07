ALTER TABLE "locations" ADD COLUMN "parent_id" integer;--> statement-breakpoint
CREATE INDEX "locations_parent" ON "locations" ("parent_id");--> statement-breakpoint
ALTER TABLE "locations" ADD CONSTRAINT "locations_parent_id_locations_id_fkey" FOREIGN KEY ("parent_id") REFERENCES "locations"("id") ON DELETE SET NULL;