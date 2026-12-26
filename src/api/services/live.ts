// Live-Signal für Lagebild, Ablaufplan, „Mein Plan“ und die Getränke: nur „es hat sich etwas geändert“, die Seite lädt dann selbst neu. So
// gelten beim Laden die normalen Zugriffsregeln.
// ponytail: ein Signal für alle Veranstaltungen und nur in diesem Prozess. Bei mehreren Instanzen
// über Postgres LISTEN/NOTIFY verteilen, bei vielen parallelen Konferenzen nach Veranstaltung trennen.
import { Repeater } from 'graphql-yoga';

const streams = new Set<{ push: () => void; stop: () => void }>();

export function announceChange(): void {
	for (const s of streams) s.push();
}

let closing = false;
export const isClosing = () => closing;

export const changes = () =>
	new Repeater<true>(async (push, stop) => {
		if (closing) return stop();
		// Hängt eine Verbindung so weit zurück, dass der Puffer voll ist, reicht das schon Wartende.
		const stream = {
			push: () => void Promise.resolve(push(true)).catch(() => {}),
			stop: () => stop()
		};
		streams.add(stream);
		await stop;
		streams.delete(stream);
	});

// Offene Verbindungen hielten sonst das Beenden des Servers auf; die Browser verbinden sich neu.
export function closeStreams(): void {
	closing = true;
	for (const s of streams) s.stop();
}
