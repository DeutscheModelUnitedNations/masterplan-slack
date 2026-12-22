// Eine Seite schickt mehrere Anfragen gleichzeitig. Ist die Sitzung abgelaufen, darf nur eine davon das
// Refresh-Token einlösen: Beim zweiten Einlösen beenden manche Anbieter die ganze Sitzung. Alle anderen
// bekommen dasselbe Ergebnis, auch wenn sie kurz danach noch mit den alten Cookies kommen.
// ponytail: nur im Speicher, reicht für die eine Instanz (docs/betrieb.md); bei mehreren gehört das in die Datenbank.
type Tokens = {
	access_token?: string | null;
	id_token?: string | null;
	refresh_token?: string | null;
};

export function shareRefresh<I extends Tokens, R extends { refreshed: boolean }>(
	process: (input: I) => Promise<R>,
	keepMs = 30_000
): (input: I) => Promise<R> {
	const running = new Map<string, Promise<R>>();
	return (input) => {
		if (!input.refresh_token) return process(input);
		const key = JSON.stringify([input.access_token, input.id_token, input.refresh_token]);
		const shared = running.get(key);
		if (shared) return shared;
		const result = process(input);
		running.set(key, result);
		const forget = () => running.delete(key);
		result.then((r) => (r.refreshed ? setTimeout(forget, keepMs).unref() : forget()), forget);
		return result;
	};
}
