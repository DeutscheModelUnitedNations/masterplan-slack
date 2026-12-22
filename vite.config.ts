import adapter from '@sveltejs/adapter-node';
import { sveltekit } from '@sveltejs/kit/vite';
import tailwindcss from '@tailwindcss/vite';
import { oidcMock } from 'oidc-mock/vite';
import { defineConfig, type Plugin, type ViteDevServer } from 'vite';

// rumble baut das Schema im Modulzustand von src/api/rumble.ts; ein einzeln neu geladener Handler
// registrierte seine Felder in den alten Builder. Deshalb bei Änderungen unter src/api/ neu starten
// und den von dort genutzten Dateien direkt unter src/lib/
// (nicht unter src/lib/api/ - dort schreibt der Start den Client, das liefe endlos). Wie im Mitgliedshub.
function restartOnApiChange() {
	return {
		name: 'restart-on-api-change',
		handleHotUpdate({ file, server }: { file: string; server: ViteDevServer }) {
			if (!/\/src\/(api\/|lib\/[^/]+\.ts$)/.test(file)) return;
			server.restart();
			return [];
		}
	};
}

// rumble bringt graphql-armor mit, das 'graphql/language/parser' importiert. Vite macht daraus im
// Server-Bündel den Pfad 'graphql/language/parser.mjs', den die exports von graphql nicht kennen.
function graphqlParser(): Plugin {
	return {
		name: 'graphql-parser',
		enforce: 'pre',
		apply: 'build',
		resolveId: (id, _importer, options) =>
			id === 'graphql/language/parser' && options?.ssr ? { id: `${id}.js`, external: true } : null
	};
}

export default defineConfig(({ mode }) => ({
	server: {
		port: 8888,
		host: '0.0.0.0'
	},
	plugins: [
		// Login-Anbieter für `bun run dev:oidc` (oidc-mock.yaml)
		mode === 'oidc' && oidcMock(),
		restartOnApiChange(),
		graphqlParser(),
		tailwindcss(),
		sveltekit({
			compilerOptions: {
				// Force runes mode for the project, except for libraries. Can be removed in svelte 6.
				runes: ({ filename }) =>
					filename.split(/[/\\]/).includes('node_modules') ? undefined : true
			},

			// Standalone Node-Server fuer den Docker-Build, siehe Dockerfile.
			adapter: adapter(),
			// Den Schutz gegen fremde Formulare übernimmt src/hooks.server.ts (mit Ausnahme für Slack).
			csrf: { trustedOrigins: ['*'] }
		})
	]
}));
