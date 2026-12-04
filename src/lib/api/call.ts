import type { CombinedError } from '@urql/core';

// Die deutsche Meldung des Servers (ohne urqls „[GraphQL] “-Präfix).
export function errorMessage(e: unknown, fallback = 'Es ist ein Fehler aufgetreten.'): string {
	const combined = e as Partial<CombinedError> | undefined;
	return combined?.graphQLErrors?.[0]?.message ?? combined?.networkError?.message ?? fallback;
}
