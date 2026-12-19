import { getOperationAST, GraphQLError, type DocumentNode, type ExecutionResult } from 'graphql';
import { dev } from '$app/environment';
import { createYoga } from './rumble';
import { announceChange } from './services/live';
import './handlers/register';

// SvelteKits HttpError ist kein Error; graphql-js macht daraus Error(JSON.stringify(body)).
const httpMessage = (e: unknown): string | null => {
	const text = e instanceof Error ? e.message : '';
	if (!text.startsWith('{')) return null;
	try {
		const body = JSON.parse(text);
		return typeof body?.message === 'string' ? body.message : null;
	} catch {
		return null;
	}
};

// Die Dienste werfen SvelteKits error(status, 'Text'); daraus wird ein GraphQL-Fehler mit genau
// dieser Meldung, bevor yoga unbekannte Fehler in Produktion maskiert.
const httpErrors = {
	onExecute: () => ({
		onExecuteDone: ({
			result,
			setResult
		}: {
			result: ExecutionResult;
			setResult: (r: ExecutionResult) => void;
		}) => {
			if (Symbol.asyncIterator in result || !result.errors) return;
			setResult({
				...result,
				errors: result.errors.map((e: GraphQLError) => {
					const message = httpMessage(e.originalError);
					return message
						? new GraphQLError(message, { path: e.path, extensions: { code: 'BAD_REQUEST' } })
						: e;
				})
			});
		}
	})
};

// Jede Mutation könnte eine Live-Ansicht betreffen (Plan, Personen, Orte, Status, Import).
const liveSignal = {
	onExecute: ({ args }: { args: { document: DocumentNode; operationName?: string | null } }) => ({
		onExecuteDone: () => {
			if (getOperationAST(args.document, args.operationName)?.operation === 'mutation')
				announceChange();
		}
	})
};

export const yoga = createYoga({
	graphqlEndpoint: '/api/graphql',
	maskedErrors: !dev,
	// yoga 6 schreibt sonst je Anfrage einen mehrzeiligen, eingefärbten „Request processed“-Eintrag
	logging: 'warn',
	plugins: [httpErrors, liveSignal]
});
