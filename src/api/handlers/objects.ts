// Ein GraphQL-Typ je Tabelle (rumble braucht jede Tabelle, die in einer Relation vorkommt).
// Die Regeln dazu stehen in src/api/rules.ts.
import '$api/rules';
import { object, query } from '$api/rumble';

type WithEdition = { edition: { project: string; year: number } };

export const EditionRef = object({ table: 'editions' });
// Liefert nebenbei den Subscription-Typ, ohne den der generierte Client nicht kompiliert.
query({ table: 'editions' });
export const EventRef = object({
	table: 'events',
	// Projekt und Jahr flach am Event, wie im Client-Typ `Event` (pothos leitet `select.with` nicht her).
	adjust: (t) => ({
		project: t.string({
			select: { with: { edition: { columns: { project: true } } } },
			resolve: (e) => (e as unknown as WithEdition).edition.project
		}),
		year: t.int({
			select: { with: { edition: { columns: { year: true } } } },
			resolve: (e) => (e as unknown as WithEdition).edition.year
		})
	})
});
export const DayRef = object({ table: 'scheduleDays' });
export const ItemRef = object({ table: 'scheduleItems' });
export const AssignmentRef = object({ table: 'scheduleAssignments' });
export const PersonRef = object({ table: 'people' });
export const LocationRef = object({ table: 'locations' });
export const GroupRef = object({ table: 'groups' });
export const GroupMemberRef = object({ table: 'groupMembers' });
export const DayStartRef = object({ table: 'personDayStarts' });
export const VehicleRef = object({ table: 'vehicles' });
export const MutedWarningRef = object({ table: 'mutedWarnings' });
export const RoleRef = object({ table: 'roles' });
export const RoleAssignmentRef = object({ table: 'roleAssignments' });
