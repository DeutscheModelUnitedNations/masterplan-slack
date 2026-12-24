// Klicks aus Slack: prüft die Signatur und führt sie mit denselben Rechten aus, die die klickende
// Person auch in der App hat (über ihre Slack-E-Mail). Für die eigene Fahrt reicht auch das an der Person
// gespeicherte Slack-Konto.
import { DENIED } from '#lib/permissions.ts';
import { createHmac, timingSafeEqual } from 'node:crypto';
import { error, isHttpError } from '@sveltejs/kit';
import { and, eq, inArray } from 'drizzle-orm';
import { ACTIONS, peopleChanges, peopleModal, type PeopleState } from '#lib/shuttleSlack.ts';
import type { Workspace } from '#lib/types.ts';
import { db, schema } from '#api/db/db.ts';
import { loadAccess } from './access';
import { setAssignment, touchItem } from './schedule';
import { berlinNow, tripChanged, workspaceOfEvent } from './shuttleBot';
import {
	addPassengerLive,
	listShuttles,
	requirePeopleOfEvent,
	setArrived,
	setDelay,
	setDeparted,
	setMissed,
	shuttleAccess,
	shuttlePeople,
	whoIsHere,
	type ShuttleAccess
} from './shuttles';
import { emailOfSlackUser, slackClient } from './slack';
import { itemSnapshot, recordItem } from './trash';

const { scheduleAssignments } = schema;
const MAX_AGE = 5 * 60;

// https://api.slack.com/authentication/verifying-requests-from-slack
export function validSignature(
	secret: string,
	timestamp: string | null,
	signature: string | null,
	body: string,
	now = Date.now()
): boolean {
	if (!secret || !timestamp || !signature || !/^\d+$/.test(timestamp)) return false;
	if (Math.abs(now / 1000 - Number(timestamp)) > MAX_AGE) return false;
	const expected = Buffer.from(
		`v0=${createHmac('sha256', secret).update(`v0:${timestamp}:${body}`).digest('hex')}`
	);
	const given = Buffer.from(signature);
	return given.length === expected.length && timingSafeEqual(given, expected);
}

interface Payload {
	type: string;
	user?: { id: string };
	trigger_id?: string;
	response_url?: string;
	actions?: { action_id: string; value?: string; selected_option?: { value: string } }[];
	view?: {
		callback_id: string;
		private_metadata: string;
		state: { values: Record<string, Record<string, { selected_options?: { value: string }[] }>> };
	};
}

// Wer eingeteilt ist oder Shuttles bearbeiten darf. Die Fahrt muss zum Workspace gehören, aus dem
// der (signierte) Klick kommt.
async function authorize(
	ws: Workspace,
	userId: string,
	itemId: number
): Promise<ShuttleAccess & { by: string }> {
	if (!Number.isInteger(itemId)) error(400, 'Shuttle nicht gefunden.');
	const email = await emailOfSlackUser(ws, userId);
	const a = await shuttleAccess(email, await loadAccess(email), itemId, { workspace: ws, userId });
	if ((await workspaceOfEvent(a.item.eventId)) !== ws) error(404, 'Shuttle nicht gefunden.');
	const by = a.passengerName ?? email;
	if (!by) error(403, 'Deine Slack-E-Mail ist nicht lesbar. Bitte hake die Fahrt in TMK-Bot ab.');
	if (!a.editor && !a.passenger) error(403, DENIED);
	return { ...a, by };
}

async function savePeople(
	item: ShuttleAccess['item'],
	before: PeopleState,
	after: { missed: number[]; added: number[] },
	by: string
): Promise<void> {
	const { missed, present, added, removed } = peopleChanges(before, after);
	await requirePeopleOfEvent(added, item.eventId);
	const snapshot = await itemSnapshot(item.id, db);
	for (const id of added) await addPassengerLive(item.id, id);
	if (removed.length) {
		// Zurücknehmen geht nur bei nachträglich Hinzugefügten, nicht bei Eingeplanten.
		const live = await db
			.select({ personId: scheduleAssignments.personId })
			.from(scheduleAssignments)
			.where(
				and(
					eq(scheduleAssignments.itemId, item.id),
					eq(scheduleAssignments.addedLive, true),
					inArray(scheduleAssignments.personId, removed)
				)
			);
		for (const { personId } of live) await setAssignment(item.id, personId, false);
	}
	if (added.length || removed.length) {
		await touchItem(item.id, by);
		await recordItem(item.id, snapshot, by, db);
	}
	// Inzwischen ausgetragene Personen überspringen, statt alles abzubrechen.
	const rows = await db
		.select({ personId: scheduleAssignments.personId })
		.from(scheduleAssignments)
		.where(eq(scheduleAssignments.itemId, item.id));
	const here = new Set(rows.map((r) => r.personId));
	for (const id of missed) if (here.has(id)) await setMissed(item.id, id, true);
	for (const id of present) if (here.has(id)) await setMissed(item.id, id, false);
}

const messageOf = (e: unknown) =>
	isHttpError(e)
		? e.body.message
		: 'Das hat nicht geklappt. Bitte versuche es noch einmal oder nutze den Masterplan.';
const report = (e: unknown) => {
	if (!isHttpError(e)) console.error('[shuttle-slack] Klick:', e instanceof Error ? e.message : e);
};

// Antwort für Slack. Klicks werden sofort quittiert (Slack wartet höchstens 3 Sekunden).
export async function handleInteraction(ws: Workspace, payload: Payload): Promise<object | null> {
	const user = payload.user?.id;
	if (!user) return null;

	if (payload.type === 'block_actions') {
		const action = payload.actions?.[0];
		if (!action || !(Object.values(ACTIONS) as string[]).includes(action.action_id)) return null;
		void (async () => {
			try {
				// Verspätung: "<Fahrt>:<Minuten>"
				const [itemId, minutes] = (action.value ?? action.selected_option?.value ?? '')
					.split(':')
					.map(Number);
				if (action.action_id === ACTIONS.people) {
					const { item } = await authorize(ws, user, itemId);
					const [shuttles, people, places] = await Promise.all([
						listShuttles(item.dayId),
						shuttlePeople(item),
						whoIsHere(item, berlinNow())
					]);
					const trip = shuttles.find((s) => s.id === itemId)!;
					const roster = people.map((p) => ({
						...p,
						place: places.get(p.id) ?? ('unknown' as const)
					}));
					await slackClient(ws).views.open({
						trigger_id: payload.trigger_id!,
						view: peopleModal(trip, roster) as never
					});
					return;
				}
				const a = await authorize(ws, user, itemId);
				if (action.action_id === ACTIONS.departed) await setDeparted(itemId, true, a.by);
				else if (action.action_id === ACTIONS.delay) await setDelay(itemId, minutes);
				else if (action.action_id === ACTIONS.undoDeparted) await setDeparted(itemId, false, a.by);
				else await setArrived(itemId, action.action_id === ACTIONS.arrived, a.by);
				tripChanged(itemId);
			} catch (e) {
				report(e);
				// Nur für die klickende Person sichtbar; die Adresse stammt aus der signierten Anfrage.
				if (payload.response_url)
					await fetch(payload.response_url, {
						method: 'POST',
						headers: { 'content-type': 'application/json' },
						body: JSON.stringify({
							response_type: 'ephemeral',
							replace_original: false,
							text: messageOf(e)
						})
					}).catch(report);
			}
		})();
		return null;
	}

	if (payload.type === 'view_submission' && payload.view?.callback_id === ACTIONS.people) {
		const values = payload.view.state.values;
		const ids = (block: string) =>
			(values[block]?.people?.selected_options ?? [])
				.map((o) => Number(o.value))
				.filter(Number.isInteger);
		try {
			const before = JSON.parse(payload.view.private_metadata) as PeopleState;
			const { item, by } = await authorize(ws, user, before.item);
			await savePeople(item, before, { missed: ids('missed'), added: ids('added') }, by);
			tripChanged(item.id);
			return null;
		} catch (e) {
			report(e);
			const block = Object.keys(values)[0] ?? 'missed';
			return { response_action: 'errors', errors: { [block]: messageOf(e) } };
		}
	}
	return null;
}
