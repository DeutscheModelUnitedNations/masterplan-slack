// Ein GraphQL-Typ je Tabelle (rumble braucht jede Tabelle, die in einer Relation vorkommt).
// Die Regeln dazu stehen in src/api/rules.ts.
import '#api/rules.ts';
import { object, query } from '#api/rumble.ts';
import { editionAliases } from '#api/mcp/alias.ts';
import { mcpEnabled } from '#api/mcp/oauth.ts';
import type { Alias } from '#api/mcp/redact.ts';

// Je Anfrage einmal pro Jahrgang ausgerechnet.
const aliasCache = new WeakMap<object, Map<number, Promise<Alias>>>();
function aliasOf(ctx: object, editionId: number) {
	let m = aliasCache.get(ctx);
	if (!m) aliasCache.set(ctx, (m = new Map()));
	if (!m.has(editionId)) m.set(editionId, editionAliases(editionId));
	return m.get(editionId)!;
}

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
export const PersonRef = object({
	table: 'people',
	// Wie KI-Assistenten die Person sehen (redact.ts): nur bei MCP an und nur für wen im Jahrgang
	// „KI-Assistent: nutzen“ hat, sonst null.
	adjust: (t) => ({
		alias: t.string({
			nullable: true,
			resolve: async (p, _args, ctx) => {
				const reach = ctx.reach('ai.use');
				if (!mcpEnabled() || (reach !== 'all' && !reach.editions.includes(p.editionId)))
					return null;
				return (await aliasOf(ctx, p.editionId))(p.name);
			}
		})
	})
});
export const LocationRef = object({ table: 'locations' });
export const GroupRef = object({ table: 'groups' });
export const GroupMemberRef = object({ table: 'groupMembers' });
export const DayStartRef = object({ table: 'personDayStarts' });
export const VehicleRef = object({ table: 'vehicles' });
export const MutedWarningRef = object({ table: 'mutedWarnings' });
export const RoleRef = object({ table: 'roles' });
export const RoleAssignmentRef = object({ table: 'roleAssignments' });
