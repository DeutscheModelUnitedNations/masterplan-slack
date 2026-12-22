import { ask } from '#lib/api/raw.ts';
// Personen, Orte und Gruppen einer Veranstaltung über GraphQL, in der Form der App-Typen.
import type { Group, Location, Person, Vehicle } from '#lib/types.ts';
import { client } from './rumbleClient/client';

export async function fetchPeople(eventId: number): Promise<Person[]> {
	return [
		...(
			await client.query.people({
				__args: { eventId },
				id: true,
				editionId: true,
				name: true,
				email: true,
				presences: true,
				noDriving: true,
				alias: true,
				slackId: true,
				slackWorkspace: true
			})
		).map((p) => ({
			...p,
			presences: (p.presences as Record<string, Person['presences']>)[eventId] ?? []
		}))
	] as Person[];
}

export async function fetchLocations(eventId: number): Promise<Location[]> {
	const rows = await client.query.locations({
		__args: { eventId },
		id: true,
		eventId: true,
		name: true,
		scope: true,
		lat: true,
		lng: true,
		address: true,
		parentId: true
	});
	return rows.map((l) => ({ ...l })) as Location[];
}

export async function fetchGroups(eventId: number): Promise<Group[]> {
	const rows = await client.query.groups({
		__args: { eventId },
		id: true,
		eventId: true,
		name: true,
		scope: true,
		members: { personId: true }
	});
	return rows.map(({ members, ...g }) => ({
		...g,
		personIds: members.map((m) => m.personId)
	})) as Group[];
}

export const fetchVehicles = async (eventId: number): Promise<Vehicle[]> =>
	(await client.query.vehicles({
		__args: { eventId },
		id: true,
		eventId: true,
		name: true,
		seats: true,
		plate: true,
		availableFrom: true,
		availableUntil: true,
		icon: true
	})) as Vehicle[];

// Autoroute zwischen zwei Orten (Server -> OSRM); null, wenn keine gefunden oder der Dienst nicht antwortet.
export type Route = { distance: number; duration: number; coordinates: [number, number][] };
export async function fetchRoute(
	from: { lat: number; lng: number },
	to: { lat: number; lng: number }
): Promise<Route | null> {
	try {
		return await ask<Route | null>('drivingRoute', {
			fromLat: from.lat,
			fromLng: from.lng,
			toLat: to.lat,
			toLng: to.lng
		});
	} catch {
		return null;
	}
}
