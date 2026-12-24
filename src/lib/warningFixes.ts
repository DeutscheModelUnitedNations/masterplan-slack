// Warnungen im Ablaufplan: „Lösen“ (was die Warnung beseitigt, fertig zum Speichern) und „Öffnen“
// (was nebeneinander im Kalender steht). Reine Funktionen, geprüft von scripts/check-warning-fixes.ts.
import { choresByPerson, suggestPeople, type Chore } from './chores';
import { busyAt, placesAt, suggestVehicle } from './itemPanel';
import { stateOf, type ItemState } from './itemState';
import { sameOrNested, type LocationIndex } from './locations';
import { plannedEnd, plannedFrom, type WarningRow } from './positions';
import { availability } from './presence';
import { isShuttle, type VehicleTrip } from './shuttles';
import { vehicleLabel, type Person, type ScheduleItem, type Vehicle } from './types';
import { parseMinutes } from './utils/dates';

export interface Fix {
	text: string;
	hint?: string;
	itemId: number;
	// Neuer Stand des Punkts und was danach gemeldet wird …
	next?: ItemState;
	done?: string;
	// … oder ein Dialog, in dem es weitergeht
	open?: 'transfer' | 'split';
}
export interface FixContext {
	// Alle Punkte des Tages
	items: ScheduleItem[];
	date: string | null;
	people: Person[];
	vehicles: Vehicle[];
	trips: VehicleTrip[];
	chores: Chore[];
	plan: { starts: Map<number, number | null>; shuttles: ScheduleItem[] } | null;
	index: LocationIndex;
}

const itemsOf = (w: WarningRow, items: ScheduleItem[]) =>
	[
		...new Set([
			...w.parts.flatMap((p) => (typeof p !== 'string' && 'itemId' in p ? [p.itemId] : [])),
			w.itemId
		])
	].flatMap((id) => items.find((i) => i.id === id) ?? []);
const named = (i: ScheduleItem) => `„${i.title}“${i.time ? ` (${i.time})` : ''}`;

export function fixesFor(w: WarningRow, ctx: FixContext): Fix[] {
	// Abgefahrene Fahrten bleiben, wie sie waren
	const items = itemsOf(w, ctx.items).filter((i) => !i.departedAt);
	const item = items.find((i) => i.id === w.itemId);
	if (!item) return [];
	const who = w.personIds;
	const nameOf = (id: number) => ctx.people.find((p) => p.id === id)?.name ?? '?';
	const names = who.length === 1 ? nameOf(who[0]) : `${who.length} Personen`;
	const are = who.length === 1 ? 'ist' : 'sind';
	const here = (p: Person, i: ScheduleItem) =>
		availability(p.presences, ctx.date, i.time, i.endTime);

	// Frei, die ganze Zeit da und laut Plan nicht woanders; wer am wenigsten hat, zuerst
	const freeFor = (i: ScheduleItem, n: number, driving: boolean) => {
		const busy = busyAt(i, ctx.items);
		const { elsewhere } = placesAt(
			ctx.plan,
			ctx.people.map((p) => p.id),
			{
				itemId: i.id,
				target: isShuttle(i) ? i.fromLocationId : i.locationId,
				time: i.time,
				shuttle: isShuttle(i)
			},
			ctx.index
		);
		const chores = choresByPerson(ctx.chores, i.id);
		return suggestPeople(
			ctx.people.filter((p) => !elsewhere.has(p.id) && !(driving && p.noDriving)),
			n,
			{
				selected: new Set([...i.personIds, ...who]),
				count: (id) =>
					i.chore
						? (chores.get(id)?.length ?? 0)
						: ctx.items.filter((o) => o.personIds.includes(id)).length,
				availability: (p) => here(p, i),
				busy: (p) => (busy.has(p.id) ? 'belegt' : '')
			}
		);
	};

	const remove = (i: ScheduleItem, text?: string): Fix[] => {
		const was = stateOf(i);
		const people = was.people.filter((p) => !who.includes(p.id));
		// Ein Punkt ohne Personen lässt sich nicht speichern
		if (!people.length || people.length === was.people.length) return [];
		const gone = was.people.filter((p) => who.includes(p.id));
		return [
			{
				text: text ?? `${who.length > 1 ? `Alle ${who.length} aus` : 'Aus'} ${named(i)} austragen`,
				hint:
					gone.some((p) => p.driver) && !people.some((p) => p.driver)
						? 'Danach sitzt dort niemand am Steuer.'
						: gone.some((p) => p.responsible) && !people.some((p) => p.responsible)
							? 'Danach ist dort niemand verantwortlich.'
							: undefined,
				itemId: i.id,
				next: { ...was, people },
				done: `${names} ${are} aus ${named(i)} ausgetragen.`
			}
		];
	};
	// Nur für eine einzelne Person, im Shuttle nur am Steuer: Mitfahrende ersetzt man nicht
	const replace = (i: ScheduleItem, n: number): Fix[] => {
		const was = stateOf(i);
		const old = who.length === 1 && was.people.find((p) => p.id === who[0]);
		if (!old || (isShuttle(i) && !old.driver)) return [];
		return freeFor(i, n, old.driver).map((p) => ({
			text: `${p.name} statt ${nameOf(old.id)} bei ${named(i)}`,
			hint: old.driver ? 'Übernimmt das Steuer.' : 'Ist dann frei.',
			itemId: i.id,
			next: { ...was, people: was.people.map((x) => (x.id === old.id ? { ...x, id: p.id } : x)) },
			done: `${p.name} ist jetzt statt ${nameOf(old.id)} bei ${named(i)}.`
		}));
	};
	const otherVehicle = (i: ScheduleItem): Fix[] => {
		const best = suggestVehicle(
			ctx.vehicles,
			ctx.trips,
			{ ...i, date: ctx.date },
			i.personIds.length,
			i.vehicleId,
			ctx.index
		);
		if (!best) return [];
		return [
			{
				text: `${vehicleLabel(best.v)} für ${named(i)} nehmen`,
				hint: `Frei, ${best.v.seats} Plätze${best.n.atStart ? ', steht schon am Start' : ''}.`,
				itemId: i.id,
				next: { ...stateOf(i), vehicleId: best.v.id },
				done: `${named(i)} fährt jetzt mit ${vehicleLabel(best.v)}.`
			}
		];
	};
	// Eine Fahrt, die alle Betroffenen rechtzeitig dorthin bringt, wo sie sein müssen
	const rideAlong = (i: ScheduleItem): Fix[] => {
		const target = isShuttle(i) ? i.fromLocationId : i.locationId;
		const at = parseMinutes(i.time);
		const plan = ctx.plan;
		if (!plan || target == null || at == null) return [];
		return ctx.items
			.filter((s) => {
				const from = parseMinutes(s.time);
				if (!isShuttle(s) || s.id === i.id || s.departedAt || from == null) return false;
				if ((plannedEnd(s) ?? from) > at) return false;
				if (s.vehicle && s.personIds.length + who.length > s.vehicle.seats) return false;
				const busy = busyAt(s, ctx.items);
				const withThem = plan.shuttles.map((x) =>
					x.id === s.id ? { ...x, personIds: [...x.personIds, ...who] } : x
				);
				return who.every((p) => {
					if (s.personIds.includes(p) || busy.has(p)) return false;
					const person = ctx.people.find((x) => x.id === p);
					if (!person || here(person, s) !== 'here') return false;
					const day = plan.starts.get(p) ?? null;
					const before = plannedFrom(day, plan.shuttles, p, from, true);
					const after = plannedFrom(day, withThem, p, at, isShuttle(i));
					return (
						before != null &&
						sameOrNested(before, s.fromLocationId!, ctx.index) &&
						after != null &&
						sameOrNested(after, target, ctx.index)
					);
				});
			})
			.slice(-2)
			.map((s) => {
				const was = stateOf(s);
				return {
					text: `In ${named(s)} mitfahren`,
					hint: s.locationLabel ?? undefined,
					itemId: s.id,
					next: { ...was, people: [...was.people, ...who.map((id) => ({ id, driver: false }))] },
					done: `${names} ${who.length === 1 ? 'fährt' : 'fahren'} jetzt in ${named(s)} mit.`
				};
			});
	};

	switch (w.kind) {
		case 'double_booked':
			return [...items.flatMap((i) => remove(i)), ...items.flatMap((i) => replace(i, 2))];
		case 'overlap':
			return [
				...items.flatMap((i) => {
					const other = items.find((o) => o.id !== i.id);
					return other ? remove(other, `Nur in ${named(i)} mitfahren`) : [];
				}),
				...items.flatMap((i) => replace(i, 2))
			];
		case 'absent':
			return [...remove(item), ...replace(item, 3)];
		case 'plan_mismatch':
		case 'chain':
			return [...rideAlong(item), ...remove(item)];
		case 'no_driving': {
			const was = stateOf(item);
			const step = (text: string, hint: string, driver: number | null): Fix => ({
				text,
				hint,
				itemId: item.id,
				next: {
					...was,
					people: [
						...was.people.map((p) => ({
							...p,
							driver: p.id === driver || (p.driver && !who.includes(p.id))
						})),
						...(driver != null && !item.personIds.includes(driver)
							? [{ id: driver, driver: true }]
							: [])
					]
				},
				done:
					driver != null
						? `${nameOf(driver)} fährt jetzt ${named(item)}.`
						: `${names} ${who.length === 1 ? 'fährt' : 'fahren'} jetzt nur noch mit.`
			});
			const last = ctx.trips.filter((t) => t.vehicleId === item.vehicleId);
			const drove = (p: Person) => last.some((t) => t.driverIds?.includes(p.id));
			const riders = ctx.people
				.filter(
					(p) =>
						item.personIds.includes(p.id) &&
						!item.driverIds.includes(p.id) &&
						!p.noDriving &&
						here(p, item) === 'here'
				)
				.toSorted((a, b) => Number(drove(b)) - Number(drove(a)))
				.slice(0, 3);
			const room = !item.vehicle || item.personIds.length < item.vehicle.seats;
			return [
				...(item.driverIds.some((id) => !who.includes(id))
					? [step(`${names} nur mitfahren lassen`, 'Am Steuer sitzt noch jemand.', null)]
					: []),
				...riders.map((p) =>
					step(
						`${p.name} ans Steuer`,
						drove(p) ? 'Fährt mit und kennt das Fahrzeug.' : 'Fährt schon mit.',
						p.id
					)
				),
				...(riders.length || !room
					? []
					: freeFor(item, 3, true).map((p) =>
							step(`${p.name} ans Steuer`, 'Hat Zeit und kommt dazu.', p.id)
						))
			];
		}
		case 'overbooked':
			return [
				...otherVehicle(item),
				{ text: 'Auf Fahrzeuge aufteilen', itemId: item.id, open: 'split' }
			];
		case 'vehicle_double':
			return items.flatMap(otherVehicle);
		case 'vehicle_unavailable':
			return otherVehicle(item);
		case 'vehicle_away':
			return [
				{
					text: 'Leerfahrt anlegen',
					hint: 'Vorausgefüllt, du speicherst selbst.',
					itemId: item.id,
					open: 'transfer'
				},
				...otherVehicle(item)
			];
		default:
			return [];
	}
}

// „Öffnen“: links die Betroffenen (bei Fahrzeugproblemen das Fahrzeug), rechts die Orte der Punkte.
// Schlüssel wie im Filter (#lib/filter).
export function compareFor(w: WarningRow, dayItems: ScheduleItem[]) {
	const items = itemsOf(w, dayItems);
	const keys = (kind: string, ids: (number | null)[]) =>
		[...new Set(ids.filter((id) => id != null))].map((id) => `${kind}${id}`);
	return {
		left: w.personIds.length
			? keys('p', w.personIds)
			: keys(
					'f',
					items.map((i) => i.vehicleId)
				),
		right: keys(
			'o',
			items.flatMap((i) => [i.fromLocationId, i.locationId])
		),
		itemIds: items.map((i) => i.id)
	};
}
