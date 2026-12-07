CREATE TABLE "person_day_starts" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "person_day_starts_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"person_id" integer NOT NULL,
	"day_id" integer NOT NULL,
	"location_id" integer NOT NULL,
	CONSTRAINT "person_day_starts_person_day" UNIQUE("person_id","day_id")
);
--> statement-breakpoint
CREATE INDEX "person_day_starts_day" ON "person_day_starts" ("day_id");--> statement-breakpoint
ALTER TABLE "person_day_starts" ADD CONSTRAINT "person_day_starts_person_id_people_id_fkey" FOREIGN KEY ("person_id") REFERENCES "people"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "person_day_starts" ADD CONSTRAINT "person_day_starts_day_id_schedule_days_id_fkey" FOREIGN KEY ("day_id") REFERENCES "schedule_days"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "person_day_starts" ADD CONSTRAINT "person_day_starts_location_id_locations_id_fkey" FOREIGN KEY ("location_id") REFERENCES "locations"("id") ON DELETE CASCADE;