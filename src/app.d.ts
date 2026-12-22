// See https://svelte.dev/docs/kit/types#app.d.ts
// for information about these interfaces
declare global {
	namespace App {
		// interface Error {}
		interface Locals {
			email: string | null;
			access: import('#lib/permissions.ts').Access;
			// Nur in Aufrufen von KI-Assistenten: Name → Pseudonym im Jahrgang (src/api/mcp/alias.ts)
			mcpAlias?: import('#api/mcp/redact.ts').Alias;
		}
		// interface PageData {}
		// interface PageState {}
		// interface Platform {}
	}
}

export {};
