import adapter from '@sveltejs/adapter-node';
import { sveltekit } from '@sveltejs/kit/vite';
import tailwindcss from '@tailwindcss/vite';
import { defineConfig } from 'vite';

export default defineConfig({
	server: {
		port: 8888,
		host: '0.0.0.0'
	},
	plugins: [
		tailwindcss(),
		sveltekit({
			compilerOptions: {
				// Force runes mode for the project, except for libraries. Can be removed in svelte 6.
				runes: ({ filename }) =>
					filename.split(/[/\\]/).includes('node_modules') ? undefined : true
			},

			// Standalone Node-Server fuer den Docker-Build, siehe Dockerfile.
			adapter: adapter(),
			// Server-Code (Datenbank, Dienste, später GraphQL) liegt unter src/api, wie im Delegator.
			alias: { $api: 'src/api' }
		})
	]
});
