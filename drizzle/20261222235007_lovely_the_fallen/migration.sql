CREATE TABLE "drink_strokes" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "drink_strokes_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"drink_id" integer NOT NULL,
	"person_id" integer NOT NULL,
	"by_id" integer,
	"by_name" text,
	"created_at" timestamp with time zone DEFAULT now() NOT NULL
);
--> statement-breakpoint
CREATE TABLE "drinks" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "drinks_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"event_id" integer NOT NULL,
	"name" text NOT NULL,
	"free" boolean DEFAULT false NOT NULL,
	"price_cents" integer,
	"available" boolean DEFAULT true NOT NULL,
	CONSTRAINT "drinks_name" UNIQUE("event_id","name")
);
--> statement-breakpoint
ALTER TABLE "events" ADD COLUMN "drinks_closed_at" timestamp with time zone;--> statement-breakpoint
CREATE INDEX "drink_strokes_drink" ON "drink_strokes" ("drink_id");--> statement-breakpoint
CREATE INDEX "drink_strokes_person" ON "drink_strokes" ("person_id");--> statement-breakpoint
ALTER TABLE "drink_strokes" ADD CONSTRAINT "drink_strokes_drink_id_drinks_id_fkey" FOREIGN KEY ("drink_id") REFERENCES "drinks"("id");--> statement-breakpoint
ALTER TABLE "drink_strokes" ADD CONSTRAINT "drink_strokes_person_id_people_id_fkey" FOREIGN KEY ("person_id") REFERENCES "people"("id") ON DELETE CASCADE;--> statement-breakpoint
ALTER TABLE "drink_strokes" ADD CONSTRAINT "drink_strokes_by_id_people_id_fkey" FOREIGN KEY ("by_id") REFERENCES "people"("id") ON DELETE SET NULL;--> statement-breakpoint
ALTER TABLE "drinks" ADD CONSTRAINT "drinks_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;