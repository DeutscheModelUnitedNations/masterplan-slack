import type { CombinedError } from '@urql/core';
import { toast } from 'svelte-sonner';

// Die deutsche Meldung des Servers (ohne urqls „[GraphQL] “-Präfix).
export function errorMessage(e: unknown, fallback = 'Es ist ein Fehler aufgetreten.'): string {
	const combined = e as Partial<CombinedError> | undefined;
	if (combined?.response?.status === 401)
		return 'Deine Anmeldung ist abgelaufen. Bitte lade die Seite neu.';
	return combined?.graphQLErrors?.[0]?.message ?? combined?.networkError?.message ?? fallback;
}

// Kein Netz oder der Server gerade nicht da (Deployment), im Unterschied zu einer Absage des Servers
export function unreachable(e: unknown): boolean {
	const { networkError, response } = (e ?? {}) as Partial<CombinedError>;
	return !!networkError && (!response || response.status >= 502);
}

// Eine Änderung ausführen; schlägt sie fehl, die Meldung des Servers zeigen. true = geklappt.
export async function act(work: () => Promise<unknown>): Promise<boolean> {
	try {
		await work();
		return true;
	} catch (e) {
		toast.error(errorMessage(e));
		return false;
	}
}
