ALTER TABLE "vehicles" ADD COLUMN "available_from" text;--> statement-breakpoint
ALTER TABLE "vehicles" ADD COLUMN "available_until" text;--> statement-breakpoint
ALTER TABLE "vehicles" ADD CONSTRAINT "vehicles_available" CHECK ("available_from" is null or "available_until" is null or "available_from" < "available_until");