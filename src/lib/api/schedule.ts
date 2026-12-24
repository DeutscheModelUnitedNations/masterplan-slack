// Tage und Programmpunkte über GraphQL, in die Form der App-Typen gebracht.
import { indexLocations, locationAddress, locationCoords } from '#lib/locations.ts';
import { isShuttle, itemLocationLabel } from '#lib/shuttles.ts';
import type { Location, ScheduleDay, ScheduleItem } from '#lib/types.ts';
import { client } from './rumbleClient/client';

// Der Client ist auf Date getippt, geliefert wird "YYYY-MM-DD".
export const isoDate = (d: Date | string | null): string | null =>
	d == null ? null : typeof d === 'string' ? d.slice(0, 10) : d.toISOString().slice(0, 10);
// Zeitstempel kommen als ISO-Text.
const stamp = (v: Date | string | null) => (v == null ? null : new Date(v));
// Postgres liefert "09:30:00", die App rechnet mit "09:30".
const hhmm = (t: string | null) => (t ? t.slice(0, 5) : null);

export async function fetchDays(eventId: number): Promise<ScheduleDay[]> {
	const days = await client.query.days({
		__args: { eventId },
		id: true,
		eventId: true,
		label: true,
		date: true,
		sortOrder: true,
		planning: true
	});
	return days.map((d) => ({ ...d, date: isoDate(d.date) }));
}

// locations: die in der Veranstaltung sichtbaren Orte, für Pfad und geerbte Koordinaten.
export async function fetchItems(dayId: number, locations: Location[]): Promise<ScheduleItem[]> {
	const index = indexLocations(locations);
	const items = await client.query.items({
		__args: { dayId },
		id: true,
		dayId: true,
		time: true,
		endTime: true,
		timeNote: true,
		title: true,
		locationId: true,
		fromLocationId: true,
		shuttleDetail: true,
		vehicleId: true,
		splitId: true,
		vehicle: {
			id: true,
			eventId: true,
			name: true,
			seats: true,
			plate: true,
			icon: true,
			availableFrom: true,
			availableUntil: true
		},
		departedAt: true,
		arrivedAt: true,
		delayMinutes: true,
		teamInfo: true,
		info: true,
		chore: true,
		needed: true,
		sortOrder: true,
		location: {
			id: true,
			eventId: true,
			name: true,
			scope: true,
			lat: true,
			lng: true,
			address: true,
			parentId: true
		},
		assignments: { personId: true, driver: true, responsible: true, missed: true, addedLive: true }
	});
	return items.map(({ assignments, ...i }) => ({
		...i,
		time: hhmm(i.time),
		endTime: hhmm(i.endTime),
		departedAt: stamp(i.departedAt),
		arrivedAt: stamp(i.arrivedAt),
		location: i.location
			? {
					...i.location,
					...(locationCoords(i.location.id, index) ?? {}),
					address: locationAddress(i.location.id, index) ?? i.location.address
				}
			: null,
		locationLabel: itemLocationLabel(i, index) ?? i.location?.name ?? null,
		personIds: assignments.map((a) => a.personId),
		driverIds: assignments.filter((a) => a.driver).map((a) => a.personId),
		responsibleIds: isShuttle(i)
			? []
			: assignments.filter((a) => a.responsible).map((a) => a.personId),
		missedIds: assignments.filter((a) => a.missed).map((a) => a.personId),
		addedIds: assignments.filter((a) => a.addedLive).map((a) => a.personId)
	})) as ScheduleItem[];
}
