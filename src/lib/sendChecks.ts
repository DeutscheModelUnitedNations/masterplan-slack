// Checkliste vor dem Slack-Versand: was an einem Tag noch offen ist. Rein, geprüft von scripts/check-send-checks.ts.
import { warningSections, type Warning } from './positions';
import { presentOn } from './presence';
import { isShuttle } from './shuttles';
import type { Person, ScheduleDay, ScheduleItem } from './types';

export interface SendCheck {
	id: 'empty' | 'planning' | 'urgent' | 'drivers' | 'account' | 'check' | 'free';
	// Geht so nicht gut raus; der Rest kann gewollt sein
	urgent: boolean;
	title: string;
	details: string[];
	// Wo man es behebt
	view: 'ablauf' | 'personen';
}

const count = (n: number, one: string, many: string) => (n === 1 ? one : `${n} ${many}`);

// Nur was offen ist, Wichtiges zuerst. warnings: ohne stummgeschaltete.
export function sendChecks(
	day: Pick<ScheduleDay, 'date' | 'planning'>,
	items: ScheduleItem[],
	people: Person[],
	warnings: Warning[]
): SendCheck[] {
	const planning: SendCheck[] = day.planning
		? [
				{
					id: 'planning',
					urgent: true,
					title: 'Der Tag ist im Planungsmodus',
					details: ['Er geht nur an den Test-Channel.'],
					view: 'ablauf'
				}
			]
		: [];
	if (!items.length)
		return [
			...planning,
			{
				id: 'empty',
				urgent: true,
				title: 'Der Tag hat noch keine Programmpunkte',
				details: [],
				view: 'ablauf'
			}
		];
	const sections = warningSections(warnings);
	const summary = (urgent: boolean) => {
		const list = sections.filter((s) => s.urgent === urgent);
		return {
			n: list.reduce((sum, s) => sum + s.rows.length, 0),
			details: list.map((s) => `${s.title} (${s.rows.length})`)
		};
	};
	const urgent = summary(true);
	const check = summary(false);
	const assigned = new Set(items.flatMap((i) => i.personIds));
	const driverless = items.filter((i) => isShuttle(i) && !i.driverIds.length);
	// Mit gespeichertem Slack-Konto kommt die Nachricht auch ohne E-Mail an
	const unknown = people.filter((p) => assigned.has(p.id) && !p.email && !p.slackId);
	const free = people.filter((p) => !assigned.has(p.id) && presentOn(p.presences, day.date));
	const all: (SendCheck & { n: number })[] = [
		{
			id: 'urgent',
			urgent: true,
			n: urgent.n,
			title: count(urgent.n, 'Eine wichtige Warnung', 'wichtige Warnungen'),
			details: urgent.details,
			view: 'ablauf'
		},
		{
			id: 'drivers',
			urgent: true,
			n: driverless.length,
			title: count(driverless.length, 'Eine Fahrt ohne Fahrer*in', 'Fahrten ohne Fahrer*in'),
			details: driverless.map((i) => [i.time, i.title].filter(Boolean).join(' ')),
			view: 'ablauf'
		},
		{
			id: 'account',
			urgent: true,
			n: unknown.length,
			title: count(unknown.length, 'Eine Person ohne E-Mail', 'Personen ohne E-Mail'),
			details: unknown.map((p) => p.name),
			view: 'personen'
		},
		{
			id: 'check',
			urgent: false,
			n: check.n,
			title: count(check.n, 'Eine Warnung zum Prüfen', 'Warnungen zum Prüfen'),
			details: check.details,
			view: 'ablauf'
		},
		{
			id: 'free',
			urgent: false,
			n: free.length,
			title: count(free.length, 'Eine Person mit leerem Tag', 'Personen mit leerem Tag'),
			details: free.map((p) => p.name),
			view: 'ablauf'
		}
	];
	return [...planning, ...all.filter((c) => c.n).map(({ n: _n, ...c }) => c)];
}
