// Tage und Programmpunkte über GraphQL, in die Form der App-Typen gebracht.
import type { ScheduleDay, ScheduleItem } from '$lib/types';
import { client } from './rumbleClient/client';

// Datum kommt je nach Exchange als Date (UTC-Mitternacht) oder als "YYYY-MM-DD".
export const isoDate = (d: Date | string | null): string | null => (d == null ? null : typeof d === 'string' ? d.slice(0, 10) : d.toISOString().slice(0, 10));
// Postgres liefert "09:30:00", die App rechnet mit "09:30".
const hhmm = (t: string | null) => (t ? t.slice(0, 5) : null);

export async function fetchDays(eventId: number): Promise<ScheduleDay[]> {
	const days = await client.query.days({ __args: { eventId }, id: true, eventId: true, label: true, date: true, sortOrder: true });
	return days.map((d) => ({ ...d, date: isoDate(d.date) }));
}

export async function fetchItems(dayId: number): Promise<ScheduleItem[]> {
	const items = await client.query.items({
		__args: { dayId },
		id: true,
		dayId: true,
		time: true,
		endTime: true,
		timeNote: true,
		title: true,
		locationId: true,
		teamInfo: true,
		sortOrder: true,
		location: { id: true, eventId: true, name: true, scope: true, lat: true, lng: true },
		assignments: { personId: true }
	});
	return items.map(({ assignments, ...i }) => ({
		...i,
		time: hhmm(i.time),
		endTime: hhmm(i.endTime),
		location: i.location ? { ...i.location } : null,
		personIds: assignments.map((a) => a.personId)
	})) as ScheduleItem[];
}
