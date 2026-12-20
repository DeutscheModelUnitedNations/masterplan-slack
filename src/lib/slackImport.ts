// Import aus Slack: aus den Mitgliedern eines Channels wird je Mitglied eine Zeile der Vorschau.
// Rein und ohne Server-Importe, damit scripts/check-slack-import.ts es direkt prüfen kann.

export interface SlackMember {
	id: string;
	name: string;
	email: string | null;
	bot: boolean;
	deleted: boolean;
}

export type ImportStatus = 'new' | 'existing' | 'skipped';

export interface ImportRow {
	slackId: string;
	name: string;
	/** Die Adresse aus Slack, falls sie nicht schon auf @dmun.de endet (für die Anzeige der Umstellung). */
	originalEmail: string | null;
	/** Wird gespeichert: immer @dmun.de oder keine. */
	email: string | null;
	status: ImportStatus;
	/** Warum übersprungen, oder was bei „schon da“ passiert. */
	note: string;
	personId: number | null;
	/** „schon da“: das Slack-Konto wird an der Person gespeichert. */
	linkSlack: boolean;
}

interface ExistingPerson {
	id: number;
	name: string;
	email: string | null;
	slackId?: string | null;
	slackWorkspace?: string | null;
}

export const DMUN_DOMAIN = 'dmun.de';

/** „max.muster@gmail.com“ → „max.muster@dmun.de“; ohne gültige Adresse null. */
export function dmunEmail(email: string | null | undefined): string | null {
	const at = email?.trim().lastIndexOf('@') ?? -1;
	if (!email || at < 1) return null;
	return `${email.trim().slice(0, at).toLowerCase()}@${DMUN_DOMAIN}`;
}

const key = (name: string) => name.trim().replace(/\s+/g, ' ').toLowerCase();

/**
 * Die Vorschau: Bots, deaktivierte und fremde Konten werden übersprungen; wer im Jahrgang schon steht
 * (gleiches Slack-Konto, gleiche E-Mail oder gleicher Name), ist „schon da“ und bekommt höchstens das
 * Slack-Konto; alle anderen sind neu. Sortiert nach Name.
 */
export function planImport(
	memberIds: string[],
	directory: Map<string, SlackMember>,
	people: ExistingPerson[],
	workspace: string
): ImportRow[] {
	const bySlack = new Map(
		people.filter((p) => p.slackId && p.slackWorkspace === workspace).map((p) => [p.slackId!, p])
	);
	const byEmail = new Map(people.filter((p) => p.email).map((p) => [p.email!.toLowerCase(), p]));
	const byName = new Map(people.map((p) => [key(p.name), p]));
	const newNames = new Set<string>();
	const newEmails = new Set<string>();

	const rows = [...new Set(memberIds)].map((id): ImportRow => {
		const m = directory.get(id);
		const base = {
			slackId: id,
			name: m?.name ?? id,
			originalEmail: null,
			email: null,
			personId: null,
			linkSlack: false
		};
		if (!m) return { ...base, status: 'skipped', note: 'Nicht in diesem Workspace' };
		if (m.bot) return { ...base, status: 'skipped', note: 'Bot' };
		if (m.deleted) return { ...base, status: 'skipped', note: 'Deaktiviert' };
		if (!m.name.trim()) return { ...base, status: 'skipped', note: 'Ohne Namen in Slack' };

		const email = dmunEmail(m.email);
		const originalEmail =
			m.email && m.email.trim().toLowerCase() !== email ? m.email.trim().toLowerCase() : null;
		const found =
			bySlack.get(id) ??
			(email ? byEmail.get(email) : undefined) ??
			(m.email ? byEmail.get(m.email.toLowerCase()) : undefined) ??
			byName.get(key(m.name));
		if (found) {
			const linkSlack = !(found.slackId && found.slackWorkspace === workspace);
			return {
				...base,
				name: found.name,
				email: found.email,
				status: 'existing',
				note: linkSlack ? 'Slack-Konto wird verknüpft' : 'Schon verknüpft',
				personId: found.id,
				linkSlack
			};
		}
		if (newNames.has(key(m.name)))
			return { ...base, status: 'skipped', note: 'Name doppelt im Channel' };
		newNames.add(key(m.name));
		// Zwei Konten, eine Adresse (z.B. privat und Verein): die zweite Person bleibt ohne E-Mail.
		const free = email && !newEmails.has(email) ? email : null;
		if (free) newEmails.add(free);
		return {
			...base,
			name: m.name.trim().replace(/\s+/g, ' '),
			email: free,
			originalEmail: free ? originalEmail : null,
			status: 'new',
			note: email && !free ? 'E-Mail doppelt, ohne E-Mail' : !email ? 'Ohne E-Mail in Slack' : ''
		};
	});
	return rows.sort((a, b) => a.name.localeCompare(b.name, 'de'));
}
