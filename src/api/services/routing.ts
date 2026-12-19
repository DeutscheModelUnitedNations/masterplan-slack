// Autoroute zwischen zwei Koordinaten über den OSRM-Server der FOSSGIS (OpenStreetMap-Daten).
// Kein API-Key; nur leichte Nutzung mit aussagekräftigem User-Agent erlaubt
// (https://routing.openstreetmap.de/about.html) - daher der Cache. Übermittelt werden nur Koordinaten.

export interface Route {
	// Meter, Sekunden, Linie als [lng, lat]
	distance: number;
	duration: number;
	coordinates: [number, number][];
}

type Point = { lat: number; lng: number };

// ponytail: Cache im Prozess, leert sich komplett ab 500 Einträgen; reicht für die Handvoll Orte einer Konferenz.
const cache = new Map<string, { at: number; route: Route | null }>();
const DAY = 86_400_000;

export const validPoint = (p: Point) =>
	Number.isFinite(p.lat) &&
	Number.isFinite(p.lng) &&
	Math.abs(p.lat) <= 90 &&
	Math.abs(p.lng) <= 180;

export async function drivingRoute(from: Point, to: Point): Promise<Route | null> {
	const key = [from.lng, from.lat, to.lng, to.lat].map((v) => v.toFixed(5)).join(',');
	const hit = cache.get(key);
	if (hit && Date.now() - hit.at < DAY) return hit.route;

	const url = `https://routing.openstreetmap.de/routed-car/route/v1/driving/${from.lng},${from.lat};${to.lng},${to.lat}?overview=full&geometries=geojson`;
	const res = await fetch(url, {
		headers: { 'User-Agent': 'dmun-tmk-bot/1.0 (github.com/DeutscheModelUnitedNations)' },
		signal: AbortSignal.timeout(8000)
	});
	if (!res.ok) throw new Error('Routenberechnung fehlgeschlagen.');
	const data = (await res.json()) as {
		code: string;
		routes?: {
			distance: number;
			duration: number;
			geometry: { coordinates: [number, number][] };
		}[];
	};
	const best = data.code === 'Ok' ? data.routes?.[0] : undefined;
	const route = best
		? { distance: best.distance, duration: best.duration, coordinates: best.geometry.coordinates }
		: null;

	if (cache.size >= 500) cache.clear();
	cache.set(key, { at: Date.now(), route });
	return route;
}
