// Text, den ein KI-Assistent zurückschreibt, enthält Pseudonyme statt Namen (redact.ts). Vor dem
// Speichern: unverändert zurückgegebener Text bleibt, wie er gespeichert ist; sonst werden bekannte
// Pseudonyme wieder zu den echten Namen. Wo der Name nicht zu erkennen ist ("[Name]"), wird abgelehnt.
import { eq } from 'drizzle-orm';
import { db, schema } from '#api/db/db.ts';
import type { MutationTool } from './mutations';
import { McpRefusal } from './graphql';
import { AMBIGUOUS, REDACTED, type Alias } from './redact';

export async function realNames(
	tool: MutationTool,
	args: Record<string, unknown>,
	alias: Alias
): Promise<Record<string, unknown>> {
	const texts = (tool.options.textArguments ?? []).filter((k) => typeof args[k] === 'string');
	if (!texts.length) return args;
	const table = tool.options.textOf && schema[tool.options.textOf];
	const [stored] = (
		table
			? await db
					.select()
					.from(table)
					.where(eq(table.id, Number(args.id)))
			: []
	) as Record<string, unknown>[];
	const out = { ...args };
	for (const key of texts) {
		const given = args[key] as string;
		const old = stored?.[key];
		if (typeof old === 'string' && alias.text(old) === given) {
			out[key] = old;
			continue;
		}
		if (given.includes(AMBIGUOUS) || given.includes(REDACTED))
			throw new McpRefusal(
				`"${key}" contains "${given.includes(AMBIGUOUS) ? AMBIGUOUS : REDACTED}", which stands for text you cannot see and would overwrite it. Send the field exactly as you read it to keep it, write it without the placeholder, or ask the user to edit it in TMK-Bot.`
			);
		out[key] = alias.restore(given);
	}
	return out;
}
