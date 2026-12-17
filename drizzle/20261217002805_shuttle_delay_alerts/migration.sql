CREATE TABLE "shuttle_alerts" (
	"id" integer PRIMARY KEY GENERATED ALWAYS AS IDENTITY (sequence name "shuttle_alerts_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1),
	"event_id" integer NOT NULL,
	"key" text NOT NULL,
	CONSTRAINT "shuttle_alerts_event_key" UNIQUE("event_id","key")
);
--> statement-breakpoint
ALTER TABLE "events" ADD COLUMN "shuttle_alert_channel" text;--> statement-breakpoint
ALTER TABLE "schedule_items" ADD COLUMN "delay_minutes" smallint DEFAULT 0 NOT NULL;--> statement-breakpoint
ALTER TABLE "shuttle_alerts" ADD CONSTRAINT "shuttle_alerts_event_id_events_id_fkey" FOREIGN KEY ("event_id") REFERENCES "events"("id") ON DELETE CASCADE;