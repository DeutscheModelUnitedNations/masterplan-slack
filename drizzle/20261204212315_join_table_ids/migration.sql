ALTER TABLE "group_members" ADD COLUMN "id" integer GENERATED ALWAYS AS IDENTITY (sequence name "group_members_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1);--> statement-breakpoint
ALTER TABLE "schedule_assignments" ADD COLUMN "id" integer GENERATED ALWAYS AS IDENTITY (sequence name "schedule_assignments_id_seq" INCREMENT BY 1 MINVALUE 1 MAXVALUE 2147483647 START WITH 1 CACHE 1);--> statement-breakpoint
ALTER TABLE "group_members" DROP CONSTRAINT "group_members_pkey";--> statement-breakpoint
ALTER TABLE "group_members" ADD PRIMARY KEY ("id");--> statement-breakpoint
ALTER TABLE "schedule_assignments" DROP CONSTRAINT "schedule_assignments_pkey";--> statement-breakpoint
ALTER TABLE "schedule_assignments" ADD PRIMARY KEY ("id");--> statement-breakpoint
ALTER TABLE "group_members" ADD CONSTRAINT "group_members_group_person" UNIQUE("group_id","person_id");--> statement-breakpoint
ALTER TABLE "schedule_assignments" ADD CONSTRAINT "schedule_assignments_item_person" UNIQUE("item_id","person_id");