import adapter from '@sveltejs/adapter-node';
import { sveltekit } from '@sveltejs/kit/vite';
import tailwindcss from '@tailwindcss/vite';
import { defineConfig, type ViteDevServer } from 'vite';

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

export default defineConfig({
	server: {
		port: 8888,
		host: '0.0.0.0'
	},
	plugins: [
		restartOnApiChange(),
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
			csrf: { trustedOrigins: ['*'] },
			// Server-Code (Datenbank, Dienste, später GraphQL) liegt unter src/api, wie im Delegator.
			alias: { $api: 'src/api' }
		})
	]
});
