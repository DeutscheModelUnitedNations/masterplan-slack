// Welches GUARD-Konto (sub) zu welcher E-Mail gehört, gemerkt bei jedem Login. Tokens für KI-Assistenten
// und für die Ansicht als andere Person nennen nur das Konto, die Rechte hängen aber an der E-Mail.
import { and, eq, ne } from 'drizzle-orm';
import { db, schema } from '#api/db/db.ts';

const { accounts } = schema;

// Nur mit einer vom Anbieter bestätigten Adresse aufrufen. Wandert eine Adresse zu einem anderen Konto,
// verliert das alte sie.
export async function rememberAccount(sub: string, email: string): Promise<void> {
	await db.transaction(async (tx) => {
		await tx.delete(accounts).where(and(eq(accounts.email, email), ne(accounts.sub, sub)));
		await tx
			.insert(accounts)
			.values({ sub, email })
			.onConflictDoUpdate({ target: accounts.sub, set: { email, seenAt: new Date() } });
	});
}

export async function emailOfAccount(sub: string): Promise<string | null> {
	const [row] = await db.select().from(accounts).where(eq(accounts.sub, sub));
	return row?.email ?? null;
}

export async function accountOfEmail(email: string): Promise<string | null> {
	const [row] = await db.select().from(accounts).where(eq(accounts.email, email));
	return row?.sub ?? null;
}
