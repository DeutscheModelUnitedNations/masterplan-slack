// send_day_plans: der Slack-Versand eines Tages für KI-Assistenten. Die Nachrichten baut der Server
// (wie die Versand-Ansicht), der Assistent nennt nur Tag, Art und auf Wunsch die Personen - Texte mit
// Namen gehen nie durch ihn hindurch. Echt (live) gehen sie nur an Personen mit sicherem Slack-Treffer;
// unsichere stehen in der Antwort und werden in der App geprüft. Live liefert ohne confirm nur eine
// Vorschau; confirm setzt allein die Freigabe in TMK-Bot (approval.ts), nie der Assistent.
import { error } from '@sveltejs/kit';
import type { Access } from '#lib/permissions.ts';
import { workspaceOf } from '#lib/types.ts';
import { getEvent } from '#api/services/events.ts';
import { requirePermission, requireSameEvent } from '#api/services/guard.ts';
import { setPersonSlack } from '#api/services/people.ts';
import { buildMessagesForDay, getDay, rememberSentPlan } from '#api/services/schedule.ts';
import { getUsers, sendMessages, slackIdsByEmail } from '#api/services/slack.ts';
import { editionAliases } from './alias';

export interface SendInput {
	dayId: number;
	live?: boolean;
	onlyChanges?: boolean;
	personIds?: number[];
	confirm?: boolean;
}

export async function sendDayPlans(access: Access, eventId: number, input: SendInput) {
	const live = input.live === true;
	requirePermission(access, live ? 'slack.send_live' : 'slack.send_test', eventId);
	await requireSameEvent('day', input.dayId, eventId);
	if (live && (await getDay(input.dayId)).planning)
		error(400, 'The day is in planning mode: switch it off (setDayPlanning) before sending live.');
	const ev = await getEvent(eventId);
	const ws = workspaceOf(ev.project);
	const alias = await editionAliases(ev.editionId);
	const entries = await buildMessagesForDay(
		input.dayId,
		{ workspace: ws, users: await getUsers(ws), byEmail: await slackIdsByEmail(ws) },
		input.onlyChanges ? (live ? 'live' : 'test') : undefined
	);
	const wanted = input.personIds ? new Set(input.personIds) : null;
	// Nicht nach include filtern: unsichere Treffer stehen sonst stillschweigend nicht in der Antwort.
	const chosen = entries.filter((e) => !wanted || wanted.has(e.personId));
	const sure = (e: (typeof entries)[number]) => !!e.slackId && e.matchQuality === 'good';
	const sendable = live ? chosen.filter(sure) : chosen;
	const unsure = live
		? chosen
				.filter((e) => !sure(e))
				.map((e) => ({
					personId: e.personId,
					name: alias(e.personName),
					match: e.slackId ? e.matchQuality : 'none'
				}))
		: [];
	const recipients = sendable.map((e) => ({
		personId: e.personId,
		name: alias(e.personName),
		items: e.nItems,
		kind: e.kind
	}));

	if (live && !input.confirm)
		return {
			preview: true,
			workspace: ws,
			recipients,
			notSentUncertainSlackMatch: unsure,
			hint: unsure.length
				? 'People without a certain Slack match are left out; the user can check and send them in the app (Slack-Versand).'
				: undefined
		};
	if (!sendable.length)
		return {
			sent: 0,
			message: 'Nobody to send to (no included people, or none with a certain Slack match).',
			notSentUncertainSlackMatch: unsure
		};

	const results = await sendMessages(
		ws,
		sendable.map((e) => ({
			recipient: e.nameSlack ?? e.personName,
			slackId: e.slackId,
			text: `${e.messageHead}\n${e.messageBody}`,
			personId: e.personId,
			plan: e.plan,
			personName: e.personName,
			confirmed: e.matchQuality === 'good'
		})),
		!live,
		async ({ personId, plan, slackId }) => {
			if (personId != null && plan) await rememberSentPlan(personId, input.dayId, !live, plan);
			// Echt geht es nur an sichere Treffer: die gelten danach als bestätigt.
			if (live && personId != null && slackId) await setPersonSlack(personId, ws, slackId);
		}
	);
	const failed = results.filter((r) => !r.ok).map((r) => r.personId);
	return {
		sent: results.filter((r) => r.ok).length,
		to: live ? 'direct messages' : 'the test channel',
		failed: recipients.filter((r) => failed.includes(r.personId)),
		notSentUncertainSlackMatch: unsure
	};
}
