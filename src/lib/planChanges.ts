// „Nur Änderungen“ im Slack-Versand: was hat sich im Tagesplan einer Person seit dem letzten Versand
// geändert? Reine Funktionen, geprüft von scripts/check-plan-changes.ts.

// So viel, wie die Person in der Nachricht gesehen hat. Mitfahrende fehlen bewusst: sonst bekäme bei
// jeder Umbuchung die ganze Fahrt eine Nachricht.
export interface PlanRow {
	id: number;
	time: string;
	title: string;
	location: string;
	drivers: string;
	// Fehlt in Ständen von vor der Einführung: gilt als leer.
	responsible?: string;
}

const TEXT = ['time', 'title', 'location', 'drivers', 'responsible'] as const;
const LABEL = {
	time: 'Uhrzeit',
	title: 'Programmpunkt',
	location: 'Ort',
	drivers: 'Fahrer*innen',
	responsible: 'Verantwortlich'
};

// Der Stand kommt beim Senden vom Browser zurück; alles Unerwartete ergibt null.
export function parsePlan(json: string): PlanRow[] | null {
	try {
		const rows: unknown = JSON.parse(json);
		if (!Array.isArray(rows) || rows.length > 500) return null;
		return rows.map((row) => {
			const r = { responsible: '', ...row };
			if (
				!Number.isInteger(r?.id) ||
				TEXT.some((k) => typeof r[k] !== 'string' || r[k].length > 2000)
			)
				throw 0;
			const { id, time, title, location, drivers, responsible } = r;
			return { id, time, title, location, drivers, responsible };
		});
	} catch {
		return null;
	}
}

// Text der Änderungen, leer = keine.
export function planChanges(before: PlanRow[], after: PlanRow[]): string {
	const old = [...before];
	const pairs = new Map<PlanRow, PlanRow>();
	// Ein Import legt alle Punkte neu an: nach der id zählt gleicher Inhalt, dann gleicher Name.
	const same = (keys: readonly (keyof PlanRow)[]) => {
		for (const row of after) {
			if (pairs.has(row)) continue;
			const at = old.findIndex((o) => keys.every((k) => (o[k] ?? '') === (row[k] ?? '')));
			if (at >= 0) pairs.set(row, old.splice(at, 1)[0]);
		}
	};
	same(['id']);
	same(TEXT);
	same(['title']);

	const line = (r: PlanRow) => [r.time, r.title, r.location].filter(Boolean).join(' · ');
	const out: string[] = [];
	for (const row of after) {
		const prev = pairs.get(row);
		if (!prev) {
			out.push(`🆕 Neu: ${line(row)}`);
			continue;
		}
		const diff = TEXT.filter((k) => (prev[k] ?? '') !== (row[k] ?? ''));
		if (diff.length)
			out.push(
				[
					`✏️ Geändert: ${line(row)}`,
					...diff.map((k) => `    ${LABEL[k]}: ${row[k] || '–'} statt ${prev[k] || '–'}`)
				].join('\n')
			);
	}
	for (const r of old) out.push(`❌ Entfällt: ${line(r)}`);
	return out.join('\n');
}
