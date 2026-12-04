import { drizzle } from 'drizzle-orm/node-postgres';
import { building } from '$app/environment';
import { env } from '$env/dynamic/private';
import { relations } from './relations';
import * as schema from './schema';

const config = { relations } as const;

// Beim `vite build` gibt es keine Datenbank - dort nur ein Platzhalter.
export const db = building
	? drizzle.mock(config)
	: drizzle({ connection: { connectionString: env.DATABASE_URL, max: 10 }, ...config });

export { schema };

/** Der Handle, den ein `db.transaction`-Callback bekommt - für Helfer, die darin laufen. */
export type Tx = Parameters<Parameters<typeof db.transaction>[0]>[0];
/** db oder eine laufende Transaktion. */
export type Executor = typeof db | Tx;
