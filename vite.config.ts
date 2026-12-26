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

// Der Login-Mock nimmt beliebige E-Mail-Adressen nur als JSON unter „custom claims“. Dieses Feld oben auf
// seiner Seite füllt das Formular aus. Nur im Dev-Server; check:all startet den Mock ohne Vite.
const EMAIL_FIELD = `<form id="any-email">
	<label for="email">Beliebige E-Mail-Adresse</label>
	<input type="email" id="email" required autofocus style="width: 100%; padding: 10px; font: inherit">
	<button class="primary" style="margin-bottom: 20px">Anmelden</button>
</form>
<script>
document.getElementById('any-email').addEventListener('submit', (e) => {
	e.preventDefault();
	const email = document.getElementById('email').value.trim().toLowerCase();
	document.getElementById('custom_sub').value = 'konto-' + email;
	document.getElementById('custom_claims').value = JSON.stringify({ email, email_verified: true });
	document.querySelector('button[name=custom]').click();
});
</script>`;
function mockEmailField(): Plugin {
	return {
		name: 'mock-email-field',
		configureServer(server) {
			server.middlewares.use('/oidc/authorize', (_req, res, next) => {
				const end = res.end.bind(res) as (body?: unknown) => typeof res;
				res.end = ((body?: unknown) =>
					end(
						typeof body === 'string' ? body.replace('</h1>', () => `</h1>${EMAIL_FIELD}`) : body
					)) as typeof res.end;
				next();
			});
		}
	};
}

export default defineConfig(({ mode }) => ({
	server: {
		port: 8888,
		host: '0.0.0.0'
	},
	plugins: [
		// Login-Anbieter für `bun run dev:oidc` (oidc-mock.yaml)
		mode === 'oidc' && mockEmailField(),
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
			csrf: { trustedOrigins: ['*'] },
			// Im Dev-Server ohne: Ein gespeicherter Stand verdeckte sonst, dass er aus ist
			...(mode !== 'production' && { serviceWorker: { register: false } })
		})
	]
}));
