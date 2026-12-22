// Rundgang durch eine Ansicht: die Tipps aus #lib/help als Schritte, mit dem DMUN-Docs-Kit (driver.js).
// Beim ersten Öffnen einer Ansicht bietet PageHead ihn an; „schon gesehen“ merkt sich der Browser.
import { HELP } from './help';
import type { View } from './types';

const KEY = 'rundgang';
// Ansichten, deren Rundgang gestartet oder abgelehnt wurde; „alle“ = nie wieder anbieten
const seen = (): string[] => {
	try {
		const list: unknown = JSON.parse(localStorage.getItem(KEY) ?? '[]');
		return Array.isArray(list) ? list : [];
	} catch {
		return [];
	}
};
export const offersTour = (view: View) =>
	HELP[view] != null && !seen().some((v) => v === view || v === 'alle');
export const rememberTour = (view: View | 'alle') =>
	localStorage.setItem(KEY, JSON.stringify([...new Set([...seen(), view])]));

export async function startTour(view: View): Promise<void> {
	rememberTour(view);
	// Erst beim Start geladen: driver.js braucht sonst niemand
	const kit = await import('@deutschemodelunitednations/docs-kit/tour');
	const visible = (at: string) =>
		(document.querySelector(`[data-tour="${at}"]`)?.getClientRects().length ?? 0) > 0;
	kit.startTour({
		tour: {
			id: view,
			steps: (HELP[view] ?? []).map((tip) => ({
				anchor: tip.at && visible(tip.at) ? tip.at : undefined,
				title: () => tip.title,
				body: () => tip.text
			}))
		},
		labels: {
			next: 'Weiter',
			previous: 'Zurück',
			done: 'Fertig',
			progress: '{{current}} von {{total}}'
		}
	});
}
