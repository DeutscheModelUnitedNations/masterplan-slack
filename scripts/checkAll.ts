// Alle Prüfungen in einem Lauf:  bun run check:all          (bun run check:quick = ohne Server)
// 1. Typen, Lint und die Selbsttests ohne Server.
// 2. Eine eigene Umgebung: Postgres als Compose-Projekt tmk-check (Port 5435), ein Mock-Login (9401),
//    ein Fake-Slack (9402) und die gebaute App (node build, 8889) mit nur den Werten von hier.
//    .env wird nirgends gelesen: dort stehen echte Slack-Tokens. Dein Dev-Server bleibt unberührt.
// 3. Demo-Daten, dann die Checks gegen diese App. Am Ende wird alles wieder abgebaut.
import { startServer } from 'oidc-mock';
import { ALERT_TEST_CHANNEL, startFakeSlack, TEST_CHANNEL } from './fakeSlack';

const quick = process.argv.includes('--quick');
// --keep: Umgebung nach dem Lauf stehen lassen (App 8889, Fake-Slack 9402), beenden mit Strg+C.
const keep = process.argv.includes('--keep');
const failed: string[] = [];

async function run(name: string, cmd: string[], env: Record<string, string> = {}) {
	const started = Date.now();
	const proc = Bun.spawn(cmd, {
		// Selbst mit --no-env-file gestartet: process.env ist die Shell, ohne .env.
		env: { ...process.env, ...env },
		stdout: 'pipe',
		stderr: 'pipe'
	});
	const [out, err, code] = await Promise.all([
		new Response(proc.stdout).text(),
		new Response(proc.stderr).text(),
		proc.exited
	]);
	const secs = ((Date.now() - started) / 1000).toFixed(0);
	console.log(`${code === 0 ? 'ok  ' : 'FAIL'} ${name} (${secs} s)`);
	if (code !== 0) {
		failed.push(name);
		// Die gescheiterten Prüfungen immer, auch wenn sie weit oben stehen
		const lines = (out + err).trim().split('\n');
		const early = lines.slice(0, -40).filter((l) => l.startsWith('FAIL'));
		console.log([...early, ...lines.slice(-40)].join('\n'));
	}
	return code === 0;
}

const bunScript = (file: string) => ['bun', '--no-env-file', `scripts/${file}`];

// ---- 1. ohne Server ----
// Laufen nebeneinander und neben dem Aufbau der Umgebung; nur der Build wartet auf svelte-check,
// weil beide .svelte-kit schreiben.
const types = run('svelte-check', ['bun', '--no-env-file', 'run', 'check']);
const serverless = [
	types,
	run('lint', ['bun', '--no-env-file', 'run', 'lint']),
	...['permissions', 'redact'].map((s) =>
		run(s, ['node', '--experimental-strip-types', `scripts/check-${s}.ts`])
	),
	...[
		'positions',
		'presence',
		'calendar',
		'plan-changes',
		'item-state',
		'item-panel',
		'warning-fixes',
		'send-checks',
		'chores',
		'drinks',
		'filter',
		'sort',
		'search',
		'day-grid',
		'day-routes',
		'matching',
		'import',
		'shuttle-slack',
		'slack-import',
		'shared-refresh',
		'handbuch'
	].map((s) => run(s, bunScript(`check-${s}.ts`)))
];

// ---- 2./3. eigene Umgebung ----
if (!quick) {
	const PG = 5435;
	const OIDC = 9401;
	const APP = 8889;
	const compose = ['docker', 'compose', '-p', 'tmk-check', '-f', 'docker-compose.dev.yaml'];
	const ports = { PG_PORT: String(PG) };
	const mock = await startServer({ config: 'oidc-mock.yaml', port: OIDC });
	const slack = startFakeSlack(9402);
	let app: ReturnType<typeof Bun.spawn> | null = null;
	const env = {
		DATABASE_URL: `postgres://masterplan:masterplan@localhost:${PG}/masterplan`,
		// Doppelt wie in einer von Hand gepflegten Liste
		ADMIN_EMAILS: 'admin@dev.test,Admin@dev.test',
		BASE_URL: `http://localhost:${APP}`,
		SLACK_FAKE_URL: slack.url,
		OIDC_URL: mock.issuer
	};
	try {
		if (await run('Postgres starten', [...compose, 'up', '-d', '--wait'], ports)) {
			const ready =
				(await run('Migrationen', ['bun', '--no-env-file', 'src/api/db/migrate.ts'], env)) &&
				(await run('Startrollen', ['bun', '--no-env-file', 'src/api/db/seed.ts'], env)) &&
				((await types) || true) &&
				(await run('Build', ['bun', '--no-env-file', 'run', 'build']));
			if (ready) {
				app = Bun.spawn(['node', 'build'], {
					env: {
						PATH: process.env.PATH!,
						...env,
						PORT: String(APP),
						ORIGIN: env.BASE_URL,
						AUTH_OIDC_ISSUER: mock.issuer,
						AUTH_OIDC_ID: 'tmk-check',
						AUTH_OIDC_SECRET: 'check',
						AUTH_OIDC_M2M_ID: 'm2m',
						AUTH_OIDC_M2M_SECRET: 'check',
						MCP_RESOURCE: `${env.BASE_URL}/mcp`,
						SLACK_API_URL: `${slack.url}/api/`,
						...Object.fromEntries(
							['MUNBW', 'MUNSH', 'DMUN'].flatMap((w) => [
								[`SLACK_TOKEN_${w}`, 'xoxb-fake'],
								[`TEST_CHANNEL_${w}`, w === 'MUNBW' ? ALERT_TEST_CHANNEL : TEST_CHANNEL],
								[`SLACK_SIGNING_SECRET_${w}`, 'fake']
							])
						),
						TZ: 'Europe/Berlin'
					},
					stdout: 'ignore',
					stderr: 'inherit'
				});
				let up = false;
				for (let i = 0; i < 60 && !up; i++) {
					up = await fetch(`${env.BASE_URL}/healthz`).then(
						(r) => r.ok,
						() => false
					);
					if (!up) await Bun.sleep(500);
				}
				if (!up) failed.push('App startet nicht');
				else if (await run('Demo-Daten', bunScript('seedDemo.ts'), env))
					// Reihen nebeneinander: abilities und ui legen beide DMUN 2091 an, flows und a11y
					// arbeiten beide mit den Demo-Daten - die dürfen sich nicht überschneiden.
					await Promise.all(
						[
							['alerts', 'offline'],
							['abilities', 'ui', 'panels'],
							['login', 'impersonation', 'tally', 'mcp', 'flows', 'a11y']
						].map(async (row) => {
							for (const s of row) await run(s, bunScript(`check-${s}.ts`), env);
						})
					);
			}
		}
	} finally {
		if (keep && app) {
			console.log(`\nUmgebung läuft weiter: ${env.BASE_URL} (Strg+C beendet und räumt auf)`);
			await new Promise<void>((done) => process.once('SIGINT', () => done()));
		}
		app?.kill();
		await app?.exited;
		slack.stop();
		await mock.close();
		await run('Umgebung abbauen', [...compose, 'down', '-v'], ports);
	}
}

await Promise.all(serverless);
console.log(
	failed.length ? `\n${failed.length} fehlgeschlagen: ${failed.join(', ')}` : '\nalles ok'
);
process.exit(failed.length ? 1 : 0);
