// Import aus Slack: die Mitglieder eines Channels als Personen des Jahrgangs anlegen. Die Vorschau
// rechnet planImport() (#lib/slackImport); der Import rechnet sie neu und traut der Auswahl nur ihre
// Slack-IDs ab, nie Namen oder Adressen aus dem Browser.
import { error } from '@sveltejs/kit';
import { planImport, type ImportRow } from '#lib/slackImport.ts';
import type { Workspace } from '#lib/types.ts';
import { createPerson, listPeople, setPersonSlack } from './people';
import { listGroups, setGroupMember } from './places';
import { channelMembers, listChannels, type SlackChannel } from './slack';

// Slack-Fehler (fehlender Scope, Bot nicht im Channel …) als lesbare Meldung statt „Internal error“.
async function slack<T>(call: () => Promise<T>): Promise<T> {
	try {
		return await call();
	} catch (e) {
		const code = (e as { data?: { error?: string } }).data?.error;
		if (!code) throw e;
		error(
			502,
			code === 'not_in_channel' || code === 'channel_not_found'
				? 'Der Bot ist nicht in diesem Channel. Lade ihn ein (/invite) und versuche es noch einmal.'
				: code === 'missing_scope'
					? 'TMK-Bot darf die Channels in Slack nicht lesen. Bitte melde das den Global Admins (Slack-Berechtigung channels:read oder groups:read).'
					: `Slack antwortet mit „${code}“.`
		);
	}
}

export const channelsOf = (ws: Workspace): Promise<SlackChannel[]> => slack(() => listChannels(ws));

export async function importPreview(
	eventId: number,
	ws: Workspace,
	channel: string
): Promise<ImportRow[]> {
	const [{ ids, directory }, people] = await Promise.all([
		slack(() => channelMembers(ws, channel)),
		listPeople(eventId)
	]);
	return planImport(ids, directory, people, ws);
}

export async function importFromSlack(
	eventId: number,
	ws: Workspace,
	channel: string,
	slackIds: string[],
	groupId: number | null,
	by: string | null
): Promise<{ created: number; linked: number; grouped: number }> {
	if (groupId != null && !(await listGroups(eventId)).some((g) => g.id === groupId))
		error(400, 'Diese Gruppe gibt es in der Veranstaltung nicht.');
	const wanted = new Set(slackIds);
	const rows = (await importPreview(eventId, ws, channel)).filter(
		(r) => wanted.has(r.slackId) && r.status !== 'skipped'
	);
	let created = 0;
	let linked = 0;
	let grouped = 0;
	for (const r of rows) {
		let personId = r.personId;
		if (r.status === 'new') {
			personId = (await createPerson(eventId, r.name, r.email, false, by)).id;
			created++;
		}
		// Das Konto kommt aus Slack selbst: kein Raten über den Namen, also gleich bestätigt.
		if (r.status === 'new' || r.linkSlack) {
			await setPersonSlack(personId!, ws, r.slackId);
			if (r.status === 'existing') linked++;
		}
		if (groupId != null) {
			await setGroupMember(groupId, personId!, true, by);
			grouped++;
		}
	}
	return { created, linked, grouped };
}
