import { drizzle } from 'drizzle-orm/node-postgres';
import { building } from '$app/env';
import * as env from '$app/env/private';
import { relations } from './relations';
import * as schema from './schema';

const config = { relations } as const;

// Beim `vite build` gibt es keine Datenbank - dort nur ein Platzhalter.
export const db = building
	? drizzle.mock(config)
	: drizzle({ connection: { connectionString: env.DATABASE_URL, max: 10 }, ...config });

// Ohne Zuhörer beendet Node die App, wenn Postgres eine ruhende Verbindung schließt (Neustart der
// Datenbank). Der Pool ersetzt sie bei der nächsten Abfrage selbst.
if (!building)
	(db.$client as import('pg').Pool).on('error', (e) =>
		console.error('Datenbankverbindung verloren:', e.message)
	);

export { schema };

/** Der Handle, den ein `db.transaction`-Callback bekommt - für Helfer, die darin laufen. */
export type Tx = Parameters<Parameters<typeof db.transaction>[0]>[0];
/** db oder eine laufende Transaktion. */
export type Executor = typeof db | Tx;
