// Für Docker/Traefik/Dokploy: 200, solange die App läuft und die Datenbank antwortet. Ohne Login.
import { sql } from 'drizzle-orm';
import { db } from '#api/db/db.ts';

export async function GET() {
	try {
		await db.execute(sql`select 1`);
		return new Response('ok');
	} catch {
		return new Response('Datenbank nicht erreichbar', { status: 503 });
	}
}
