import { defineRelations } from 'drizzle-orm';
import * as schema from './schema';

// Die Verknüpfungstabellen (schedule_assignments, group_members) sind eigene Relationen statt
// Many-to-many-Abkürzungen: so bleiben sie in Filtern der Zugriffsregeln erreichbar.
export const relations = defineRelations(schema, (r) => ({
	editions: {
		events: r.many.events(),
		people: r.many.people(),
		roleAssignments: r.many.roleAssignments()
	},
	events: {
		edition: r.one.editions({ from: r.events.editionId, to: r.editions.id, optional: false }),
		days: r.many.scheduleDays(),
		items: r.many.scheduleItems(),
		locations: r.many.locations(),
		groups: r.many.groups(),
		vehicles: r.many.vehicles(),
		mutedWarnings: r.many.mutedWarnings()
	},
	mutedWarnings: {
		event: r.one.events({ from: r.mutedWarnings.eventId, to: r.events.id, optional: false })
	},
	people: {
		edition: r.one.editions({ from: r.people.editionId, to: r.editions.id, optional: false }),
		assignments: r.many.scheduleAssignments(),
		memberships: r.many.groupMembers(),
		dayStarts: r.many.personDayStarts()
	},
	scheduleDays: {
		event: r.one.events({ from: r.scheduleDays.eventId, to: r.events.id, optional: false }),
		items: r.many.scheduleItems(),
		starts: r.many.personDayStarts()
	},
	personDayStarts: {
		person: r.one.people({ from: r.personDayStarts.personId, to: r.people.id, optional: false }),
		day: r.one.scheduleDays({
			from: r.personDayStarts.dayId,
			to: r.scheduleDays.id,
			optional: false
		}),
		location: r.one.locations({
			from: r.personDayStarts.locationId,
			to: r.locations.id,
			optional: false
		})
	},
	scheduleItems: {
		day: r.one.scheduleDays({
			from: r.scheduleItems.dayId,
			to: r.scheduleDays.id,
			optional: false
		}),
		event: r.one.events({ from: r.scheduleItems.eventId, to: r.events.id, optional: false }),
		location: r.one.locations({
			from: r.scheduleItems.locationId,
			to: r.locations.id,
			alias: 'item_location'
		}),
		fromLocation: r.one.locations({
			from: r.scheduleItems.fromLocationId,
			to: r.locations.id,
			alias: 'item_from_location'
		}),
		vehicle: r.one.vehicles({ from: r.scheduleItems.vehicleId, to: r.vehicles.id }),
		assignments: r.many.scheduleAssignments()
	},
	vehicles: {
		event: r.one.events({ from: r.vehicles.eventId, to: r.events.id, optional: false }),
		items: r.many.scheduleItems()
	},
	scheduleAssignments: {
		item: r.one.scheduleItems({
			from: r.scheduleAssignments.itemId,
			to: r.scheduleItems.id,
			optional: false
		}),
		person: r.one.people({ from: r.scheduleAssignments.personId, to: r.people.id, optional: false })
	},
	locations: {
		event: r.one.events({ from: r.locations.eventId, to: r.events.id, optional: false }),
		parent: r.one.locations({
			from: r.locations.parentId,
			to: r.locations.id,
			alias: 'location_parent'
		}),
		children: r.many.locations({ alias: 'location_parent' }),
		items: r.many.scheduleItems({ alias: 'item_location' }),
		shuttlesFrom: r.many.scheduleItems({ alias: 'item_from_location' }),
		dayStarts: r.many.personDayStarts()
	},
	groups: {
		event: r.one.events({ from: r.groups.eventId, to: r.events.id, optional: false }),
		members: r.many.groupMembers()
	},
	groupMembers: {
		group: r.one.groups({ from: r.groupMembers.groupId, to: r.groups.id, optional: false }),
		person: r.one.people({ from: r.groupMembers.personId, to: r.people.id, optional: false })
	},
	roles: {
		assignments: r.many.roleAssignments()
	},
	roleAssignments: {
		role: r.one.roles({ from: r.roleAssignments.roleId, to: r.roles.id, optional: false }),
		edition: r.one.editions({ from: r.roleAssignments.editionId, to: r.editions.id })
	}
}));
