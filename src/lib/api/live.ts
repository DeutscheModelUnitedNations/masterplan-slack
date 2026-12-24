// Live-Signal vom Server (src/api/services/live.ts): ruft `load` nach jeder Änderung und nach jedem
// Verbindungsaufbau auf, damit nichts fehlt, was dazwischen passiert ist. Nur solange die Seite
// sichtbar ist: Hintergrund-Tabs laden nichts und belegen keine der wenigen Verbindungen.
const URL_LIVE = `/api/graphql?query=${encodeURIComponent('subscription { dataChanged }')}`;

// spreadMs verteilt das Nachladen zufällig, wenn viele Geräte dasselbe Signal bekommen.
export function liveReload(
	load: () => Promise<unknown>,
	onState: (live: boolean) => void,
	spreadMs = 0
): () => void {
	let source: EventSource | null = null;
	let retry: ReturnType<typeof setTimeout> | undefined;
	let stopped = false;
	let dirty = false;
	let busy = false;

	// Nie zwei Ladevorgänge gleichzeitig; Signale währenddessen ergeben zusammen einen weiteren.
	async function reload() {
		dirty = true;
		if (busy) return;
		busy = true;
		while (dirty) {
			await new Promise((r) => setTimeout(r, 250 + Math.random() * spreadMs));
			if (stopped) return;
			dirty = false;
			await load().catch((e) => console.error('[live]', e));
		}
		busy = false;
	}

	function disconnect() {
		clearTimeout(retry);
		source?.close();
		source = null;
		onState(false);
	}

	function connect() {
		disconnect();
		if (document.hidden) return;
		const es = (source = new EventSource(URL_LIVE));
		es.addEventListener('open', () => {
			onState(true);
			reload();
		});
		es.addEventListener('next', reload);
		es.addEventListener('error', () => {
			onState(false);
			// Nach einer Fehlerantwort (z. B. 502 während eines Deployments) gibt der Browser auf.
			if (es.readyState === EventSource.CLOSED)
				retry = setTimeout(connect, 5000 + Math.random() * 5000);
		});
	}

	document.addEventListener('visibilitychange', connect);
	connect();
	return () => {
		stopped = true;
		document.removeEventListener('visibilitychange', connect);
		disconnect();
	};
}
