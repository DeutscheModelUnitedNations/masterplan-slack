import { Client, fetchExchange } from '@urql/core';

// Ohne Cache: die Ansichten laden nach jeder Änderung selbst neu, ein Cache zeigte sonst veraltete
// Listen. ponytail: graphcache wie im Delegator, falls die Neuladerei einmal zu langsam wird.
// Bewusst ohne rumbles nativeDateExchange: der macht auch aus Texten wie einem Tag namens
// „2026-03-12“ ein Datum. Zeitstempel wandeln die Loader selbst um.
// Zeigt diese Seite „angemeldet als …“? Dann sagt es jede Anfrage dazu: Ist das inzwischen abgelaufen oder
// in einem anderen Tab beendet, lehnt der Server ab, statt mit den eigenen Rechten weiterzumachen.
let impersonating = false;
export const setImpersonating = (on: boolean) => (impersonating = on);
export const impersonationHeader = (): Record<string, string> =>
	impersonating ? { 'x-impersonating': '1' } : {};

export const urqlClient = new Client({
	url: '/api/graphql',
	exchanges: [fetchExchange],
	fetchOptions: () => ({ headers: impersonationHeader() }),
	requestPolicy: 'network-only'
});
