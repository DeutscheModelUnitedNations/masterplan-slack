import { Client, fetchExchange } from '@urql/core';

// Ohne Cache: die Ansichten laden nach jeder Änderung selbst neu, ein Cache zeigte sonst veraltete
// Listen. ponytail: graphcache wie im Delegator, falls die Neuladerei einmal zu langsam wird.
// Bewusst ohne rumbles nativeDateExchange: der macht auch aus Texten wie einem Tag namens
// „2026-03-12“ ein Datum. Zeitstempel wandeln die Loader selbst um.
export const urqlClient = new Client({
	url: '/api/graphql',
	exchanges: [fetchExchange],
	requestPolicy: 'network-only'
});
