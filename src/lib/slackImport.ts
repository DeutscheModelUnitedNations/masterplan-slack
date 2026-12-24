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
	/** „schon da“ nur über den Namen oder die geratene @dmun.de-Adresse: nicht vorauswählen. */
	uncertain: boolean;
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
 * Slack-Konto; alle anderen sind neu. Jede Person gehört zu höchstens einem Mitglied, das sicherste
 * Merkmal zuerst. Sortiert nach Name.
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

	const ids = [...new Set(memberIds)];
	const claims = new Map<string, { person: ExistingPerson; by: 'slack' | 'email' | 'guess' }>();
	const claimed = new Set<number>();
	const claim = (
		by: 'slack' | 'email' | 'guess',
		find: (m: SlackMember) => ExistingPerson | undefined
	) => {
		for (const id of ids) {
			const m = directory.get(id);
			if (!m || m.bot || m.deleted || claims.has(id)) continue;
			const person = find(m);
			if (!person || claimed.has(person.id)) continue;
			claims.set(id, { person, by });
			claimed.add(person.id);
		}
	};
	const guessed = (m: SlackMember) => byEmail.get(dmunEmail(m.email) ?? '');
	const named = (m: SlackMember) => byName.get(key(m.name));
	claim('slack', (m) => bySlack.get(m.id));
	claim('email', (m) => byEmail.get(m.email?.trim().toLowerCase() ?? ''));
	// Geratene Adresse und Name passen zur selben Person: so sicher wie die Adresse selbst
	claim('email', (m) => (guessed(m) === named(m) ? guessed(m) : undefined));
	claim('guess', guessed);
	claim('guess', named);

	const rows = ids.map((id): ImportRow => {
		const m = directory.get(id);
		const base = {
			slackId: id,
			name: m?.name ?? id,
			originalEmail: null,
			email: null,
			personId: null,
			linkSlack: false,
			uncertain: false
		};
		if (!m) return { ...base, status: 'skipped', note: 'Nicht in diesem Workspace' };
		if (m.bot) return { ...base, status: 'skipped', note: 'Bot' };
		if (m.deleted) return { ...base, status: 'skipped', note: 'Deaktiviert' };
		if (!m.name.trim()) return { ...base, status: 'skipped', note: 'Ohne Namen in Slack' };

		const email = dmunEmail(m.email);
		const originalEmail =
			m.email && m.email.trim().toLowerCase() !== email ? m.email.trim().toLowerCase() : null;
		const match = claims.get(id);
		if (match) {
			const found = match.person;
			const linkSlack = !(found.slackId && found.slackWorkspace === workspace);
			const uncertain = linkSlack && match.by === 'guess';
			return {
				...base,
				name: found.name,
				email: found.email,
				status: 'existing',
				note: uncertain
					? `Unsicher, bitte prüfen: in Slack „${m.name.trim()}“${m.email ? `, ${m.email.trim().toLowerCase()}` : ''}`
					: linkSlack
						? 'Slack-Konto wird gespeichert'
						: match.by === 'slack'
							? 'Slack-Konto schon gespeichert'
							: 'Schon ein anderes Slack-Konto gespeichert',
				personId: found.id,
				linkSlack,
				uncertain
			};
		}
		if (newNames.has(key(m.name)))
			return { ...base, status: 'skipped', note: 'Name doppelt im Channel' };
		if (named(m)) return { ...base, status: 'skipped', note: 'Name gehört schon zu einer Person' };
		newNames.add(key(m.name));
		// Zwei Konten, eine Adresse (z. B. privat und Verein): die zweite Person bleibt ohne E-Mail.
		const free = email && !newEmails.has(email) && !byEmail.has(email) ? email : null;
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
