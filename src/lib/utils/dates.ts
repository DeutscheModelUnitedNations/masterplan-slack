// Datums-Helfer fuer die Tages-Tabs und die Jetzt-Markierung. Bewusst in
// Browser-Lokalzeit - Nutzende und Konferenz sitzen in derselben Zeitzone.

export function toISODate(d: Date): string {
	return `${d.getFullYear()}-${String(d.getMonth() + 1).padStart(2, '0')}-${String(d.getDate()).padStart(2, '0')}`;
}

export function todayISO(): string {
	return toISODate(new Date());
}

// "2026-09-27" -> "So, 27.09."
export function formatDayShort(iso: string): string {
	const [y, m, d] = iso.split('-').map(Number);
	const weekday = new Date(y, m - 1, d).toLocaleDateString('de-DE', { weekday: 'short' });
	return `${weekday}, ${String(d).padStart(2, '0')}.${String(m).padStart(2, '0')}.`;
}

// Tab, der beim Laden vorausgewaehlt wird: heute, sonst der naechste kommende
// Tag, sonst der erste.
export function pickInitialDay<T extends { date: string | null }>(days: T[]): T | undefined {
	const today = todayISO();
	return (
		days.find((d) => d.date === today) ??
		days
			.filter((d) => d.date && d.date > today)
			.sort((a, b) => a.date!.localeCompare(b.date!))[0] ??
		days[0]
	);
}

// "HH:MM" (auch "9:30") in Minuten seit Mitternacht; null bei leer/ungueltig.
// Minuten seit Mitternacht → „HH:MM“ (über Mitternacht hinaus wieder ab 00:00)
export const formatMinutes = (m: number) =>
	`${String(Math.floor(m / 60) % 24).padStart(2, '0')}:${String(m % 60).padStart(2, '0')}`;

// Als Ende eines Tages heißt Mitternacht 24:00
export const formatEnd = (m: number) => (m === 1440 ? '24:00' : formatMinutes(m));

export function parseMinutes(t: string | null | undefined): number | null {
	if (!t) return null;
	const m = /^(\d{1,2}):(\d{2})/.exec(t.trim());
	if (!m) return null;
	const h = Number(m[1]);
	const mm = Number(m[2]);
	if (h > 23 || mm > 59) return null;
	return h * 60 + mm;
}

// „2026-03-09“ bzw. „2026-03-09T10:00“ um days Tage verschieben; Uhrzeit bleibt.
export function shiftDate(value: string | null, days: number): string | null {
	if (!value) return value;
	const d = new Date(`${value.slice(0, 10)}T00:00:00Z`);
	d.setUTCDate(d.getUTCDate() + days);
	return d.toISOString().slice(0, 10) + value.slice(10);
}
