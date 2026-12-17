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
CREATE INDEX "sent_plans_day" ON "sent_plans" ("day_id");--> statement-breakpoint
ALTER TABLE "sent_plans" ADD CONSTRAINT "sent_plans_person_id_people_id_fkey" FOREIGN KEY ("person_id") REFERENCES "people"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "sent_plans" ADD CONSTRAINT "sent_plans_day_id_schedule_days_id_fkey" FOREIGN KEY ("day_id") REFERENCES "schedule_days"("id") ON DELETE CASCADE;