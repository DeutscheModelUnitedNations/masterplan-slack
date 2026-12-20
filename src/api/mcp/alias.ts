// Die Pseudonyme eines Jahrgangs (redact.ts), für KI-Assistenten und das Feld People.alias in der App.
import { env } from '$env/dynamic/private';
import { asc, eq } from 'drizzle-orm';
import { db, schema } from '$api/db/db';
import { aliasesFor, type Alias } from './redact';

export async function editionAliases(editionId: number): Promise<Alias> {
	const rows = await db
		.select({ name: schema.people.name })
		.from(schema.people)
		.where(eq(schema.people.editionId, editionId))
		.orderBy(asc(schema.people.id));
	return aliasesFor(
		rows.map((r) => r.name),
		env.MCP_SECRET ?? ''
	);
}
