// Gibt eine Mutation für KI-Assistenten frei: `extensions: mcpTool({ … })` an ihrer Definition macht
// sie zu einem Tool (mutations.ts baut es aus dem Feld). Ohne ist sie über MCP nicht erreichbar.
//
// Das Tool nimmt die Argumente der Mutation, außer Text (String/JSON) - der nur, wenn textArguments ihn
// nennt und damit erklärt, dass er von Dingen handelt (Titel, Ortsname), nie von Personen.
export interface McpToolOptions {
	/** Ersetzt die Beschreibung des Felds für den Assistenten. */
	description?: string;
	/** Text-Argumente, die von Dingen handeln, nie von Personen. */
	textArguments?: string[];
	/**
	 * Erreicht Leute außerhalb des Teams (Teilnehmende, echte Slack-DMs): dann passiert erst etwas, wenn
	 * die Person es in TMK-Bot freigibt (approval.ts). Eine Funktion entscheidet nach den Argumenten (z.B. nur mode: "live").
	 */
	outward?: true | ((args: Record<string, unknown>) => boolean);
}

export const mcpTool = (options: McpToolOptions = {}) => ({ mcp: options });

export const mcpOptionsOf = (extensions: unknown): McpToolOptions | undefined =>
	(extensions as { mcp?: McpToolOptions } | null | undefined)?.mcp;
