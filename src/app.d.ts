// See https://svelte.dev/docs/kit/types#app.d.ts
// for information about these interfaces
declare global {
	namespace App {
		// interface Error {}
		interface Locals {
			email: string | null;
			access: import('$lib/permissions').Access;
		}
		// interface PageData {}
		// interface PageState {}
		// interface Platform {}
	}
}

export {};
