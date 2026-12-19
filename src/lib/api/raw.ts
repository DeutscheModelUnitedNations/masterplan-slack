// Abfragen und Änderungen mit JSON- oder Zahl-Ergebnis: Der erzeugte rumble-Client tippt deren Argumente
// und Ergebnis nicht passend (ObjectFieldSelection<number> …). Hier einmal umgewandelt statt an jedem
// Aufruf; der Name ist geprüft, das Ergebnis gibt der Aufruf an.
import { client } from './rumbleClient/client';

type Call = (selection: { __args: object }) => PromiseLike<unknown>;
export const ask = <T>(name: keyof typeof client.query, args: object) =>
	(client.query[name] as unknown as Call)({ __args: args }) as Promise<T>;
export const change = <T = unknown>(name: keyof typeof client.mutate, args: object) =>
	(client.mutate[name] as unknown as Call)({ __args: args }) as Promise<T>;
