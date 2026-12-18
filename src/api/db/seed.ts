// Startrollen, nur angelegt solange es noch gar keine Rolle gibt - danach frei editierbar.
// Läuft nach den Migrationen (docker-entrypoint.sh) bzw. lokal per `bun run db:seed`.
import { drizzle } from 'drizzle-orm/node-postgres';
import { roles } from './schema';

const STARTER_ROLES: { name: string; permissions: string[] }[] = [
	{
		name: 'Planung',
		permissions: [
			'schedule.edit',
			'people.edit',
			'groups.edit',
			'locations.edit',
			'data.import',
			'data.export'
		]
	},
	{ name: 'Versand', permissions: ['schedule.read', 'people.read', 'slack.send_live'] },
	{ name: 'Lesen', permissions: ['schedule.read', 'people.read', 'groups.read', 'locations.read'] }
];

const url = process.env.DATABASE_URL;
if (!url) throw new Error('DATABASE_URL ist nicht gesetzt.');

const db = drizzle(url);
const existing = await db.$count(roles);
if (existing === 0) {
	await db.insert(roles).values(STARTER_ROLES);
	console.log(`${STARTER_ROLES.length} Startrollen angelegt.`);
}
await db.$client.end();
