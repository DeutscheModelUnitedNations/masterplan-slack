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
	/**
	 * Was die Änderung an Fahrten trifft (args mit eventId): Gehen dazu gerade echte Slack-Nachrichten
	 * („live“), braucht sie dieselbe Freigabe (riders.ts). Jede Mutation, die eine Fahrt ändert, nennt es.
	 */
	riders?: (args: Record<string, unknown>) => RiderTargets;
	/** Tabelle zu `id`, deren Spalten wie die textArguments heißen: Unverändertes bleibt wörtlich (text.ts). */
	textOf?: 'scheduleItems' | 'scheduleDays' | 'vehicles' | 'locations' | 'groups';
}

/** Betroffene ids (einzeln oder Liste). newTripOn: Tage, auf denen eine Fahrt entsteht. */
export interface RiderTargets {
	items?: unknown;
	days?: unknown;
	newTripOn?: unknown;
	vehicles?: unknown;
	locations?: unknown;
	trash?: unknown;
	event?: unknown;
}

export const mcpTool = (options: McpToolOptions = {}) => ({ mcp: options });

export const mcpOptionsOf = (extensions: unknown): McpToolOptions | undefined =>
	(extensions as { mcp?: McpToolOptions } | null | undefined)?.mcp;
