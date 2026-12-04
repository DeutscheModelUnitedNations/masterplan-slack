import { nativeDateExchange } from '@m1212e/rumble/client';
import { Client, fetchExchange } from '@urql/core';

// Ohne Cache: die Ansichten laden nach jeder Änderung selbst neu, ein Cache zeigte sonst veraltete
// Listen. ponytail: graphcache wie im Delegator, falls die Neuladerei einmal zu langsam wird.
export const urqlClient = new Client({
	url: '/api/graphql',
	exchanges: [nativeDateExchange, fetchExchange],
	requestPolicy: 'network-only'
});
