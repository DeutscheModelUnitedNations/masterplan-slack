CREATE TABLE "vehicles" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "vehicles_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"event_id" integer NOT NULL,
	"name" text NOT NULL,
	"seats" smallint NOT NULL,
	"plate" text,
	CONSTRAINT "vehicles_seats" CHECK ("seats" between 1 and 99)
);
--> statement-breakpoint
ALTER TABLE "people" ADD COLUMN "no_driving" boolean DEFAULT false NOT NULL;--> statement-breakpoint
ALTER TABLE "schedule_items" ADD COLUMN "vehicle_id" integer;--> statement-breakpoint
CREATE INDEX "vehicles_event" ON "vehicles" ("event_id");--> statement-breakpoint
ALTER TABLE "schedule_items" ADD CONSTRAINT "schedule_items_vehicle_id_vehicles_id_fkey" FOREIGN KEY ("vehicle_id") REFERENCES "vehicles"("id") ON DELETE SET NULL;--> statement-breakpoint
ALTER TABLE "vehicles" ADD CONSTRAINT "vehicles_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;