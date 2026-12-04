// Migrationen beim Start des Containers (docker-entrypoint.sh) bzw. lokal per `bun run db:migrate`.
// Bewusst ohne SvelteKit- und drizzle-kit-Import, damit es als eigenes Bündel im Release-Image läuft
// (drizzle-kit gehört nicht ins Image). Liest den Ordner drizzle/ wie drizzle-kit selbst.
import { drizzle } from 'drizzle-orm/node-postgres';
import { migrate } from 'drizzle-orm/node-postgres/migrator';

const url = process.env.DATABASE_URL;
if (!url) throw new Error('DATABASE_URL ist nicht gesetzt.');

const db = drizzle(url);
await migrate(db, { migrationsFolder: './drizzle' });
await db.$client.end();
console.log('Migrationen angewendet.');
