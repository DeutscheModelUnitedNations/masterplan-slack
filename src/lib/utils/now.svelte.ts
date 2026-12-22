import { plannedEnd } from '#lib/positions.ts';
import type { ScheduleItem } from '#lib/types.ts';
import { parseMinutes, toISODate } from './dates';

// Laufende Uhr für die Jetzt-Markierung in Liste und Kalender; tickt, solange die Komponente da ist.
export function useNow() {
	let now = $state(new Date());
	$effect(() => {
		const timer = setInterval(() => (now = new Date()), 30_000);
		return () => clearInterval(timer);
	});
	return {
		get minutes() {
			return now.getHours() * 60 + now.getMinutes();
		},
		get label() {
			return `${String(now.getHours()).padStart(2, '0')}:${String(now.getMinutes()).padStart(2, '0')}`;
		},
		isToday: (date: string | null) => date != null && date === toISODate(now)
	};
}

export type Phase = 'past' | 'current' | 'upcoming';
// Ohne Endzeit zählt ein Punkt 30 Minuten als laufend.
export function phaseOf(item: ScheduleItem, minutes: number): Phase | null {
	const start = parseMinutes(item.time);
	if (start == null) return null;
	if ((plannedEnd(item) ?? start + 30) <= minutes) return 'past';
	return start <= minutes ? 'current' : 'upcoming';
}
