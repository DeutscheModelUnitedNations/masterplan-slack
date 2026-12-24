// Slack: Status, Nutzerliste, Nachrichten bauen und versenden. Der Workspace folgt dem Projekt der
// Veranstaltung; die Seite schickt ihn mit (von Hand gewählt gilt er nur für die Anfrage).
import type { MessageEntry, SlackStatus, SlackUser } from '#lib/types.ts';
import { error } from '@sveltejs/kit';
import { workspaceOf } from '#lib/types.ts';
import { schemaBuilder } from '#api/rumble.ts';
import { mcpTool } from '#api/mcp/mcpTool.ts';
import { getEvent } from '#api/services/events.ts';
import {
	requireOn,
	requirePermission,
	requireSameEvent,
	requireSomewhere
} from '#api/services/guard.ts';
import { listPeople, setPersonSlack } from '#api/services/people.ts';
import {
	buildMessagesForDay,
	getDay,
	outdatedPlans,
	rememberSentPlan
} from '#api/services/schedule.ts';
import { openSendChecks, requirePeopleOfEvent } from '#api/services/shuttles.ts';
import {
	getStatus,
	getUsers,
	slackIdsByEmail,
	refreshSlackData,
	sendMessages,
	summarizeSend
} from '#api/services/slack.ts';
import { workspaceParam } from '#api/services/slackParams.ts';
import { channelsOf, importFromSlack, importPreview } from '#api/services/slackImport.ts';
import type { Access } from '#lib/permissions.ts';

// Import aus Slack: legt Personen an und speichert Slack-Konten. Workspace = Projekt der Veranstaltung.
async function importWorkspace(access: Access, eventId: number) {
	requirePermission(access, 'people.edit', eventId);
	requirePermission(access, 'slack.send_test', eventId);
	return workspaceOf((await getEvent(eventId)).project);
}

const StatusRef = schemaBuilder.objectRef<SlackStatus>('SlackStatus').implement({
	fields: (t) => ({
		connected: t.exposeBoolean('connected'),
		team: t.exposeString('team', { nullable: true }),
		user: t.exposeString('user', { nullable: true }),
		age: t.exposeString('age', { nullable: true }),
		workspace: t.exposeString('workspace')
	})
});
const UserRef = schemaBuilder.objectRef<SlackUser>('SlackUser').implement({
	fields: (t) => ({
		id: t.exposeString('id'),
		realName: t.exposeString('realName'),
		label: t.exposeString('label')
	})
});
const MessageRef = schemaBuilder.objectRef<MessageEntry>('MessageEntry').implement({
	fields: (t) => ({
		personId: t.exposeInt('personId'),
		kind: t.exposeString('kind'),
		plan: t.exposeString('plan'),
		personName: t.exposeString('personName'),
		slackId: t.exposeString('slackId', { nullable: true }),
		matchedBy: t.exposeString('matchedBy'),
		nameSlack: t.exposeString('nameSlack', { nullable: true }),
		matchScore: t.exposeFloat('matchScore'),
		matchQuality: t.exposeString('matchQuality'),
		nItems: t.exposeInt('nItems'),
		include: t.exposeBoolean('include'),
		messageHead: t.exposeString('messageHead'),
		messageBody: t.exposeString('messageBody')
	})
});
const SendEntry = schemaBuilder.inputType('SendEntry', {
	fields: (t) => ({
		recipient: t.string({ required: true }),
		slackId: t.string(),
		text: t.string({ required: true }),
		personId: t.int(),
		plan: t.string(),
		// Konto ist bestätigt (von Hand gewählt, gespeichert oder sicherer Treffer): nach echtem Versand merken
		confirmed: t.boolean()
	})
});

// Ohne Angabe: DMUN (Status und Nutzerliste haben keinen Veranstaltungsbezug).
const ws = (value: string | null | undefined) => workspaceParam(value) ?? 'DMUN';

schemaBuilder.queryFields((t) => ({
	slackStatus: t.field({
		type: StatusRef,
		args: { workspace: t.arg.string() },
		resolve: (_root, { workspace }, ctx) => {
			requireSomewhere(ctx.access, 'slack.send_test');
			return getStatus(ws(workspace));
		}
	}),
	slackUsers: t.field({
		type: [UserRef],
		args: { workspace: t.arg.string() },
		resolve: (_root, { workspace }, ctx) => {
			requireSomewhere(ctx.access, 'slack.send_test');
			return getUsers(ws(workspace));
		}
	}),
	// Tage, an denen Personen seit dem letzten echten Versand einen anderen Plan haben.
	outdatedPlans: t.field({
		type: 'JSON',
		args: { eventId: t.arg.int({ required: true }) },
		resolve: (_root, { eventId }, ctx) => {
			requirePermission(ctx.access, 'slack.send_test', eventId);
			return outdatedPlans(eventId);
		}
	}),
	// Checkliste vor dem Versand: SendCheck[] (#lib/sendChecks). Nennt nicht mehr als die Nachrichten selbst.
	sendChecks: t.field({
		type: 'JSON',
		args: { dayId: t.arg.int({ required: true }) },
		resolve: async (_root, { dayId }, ctx) => {
			await requireOn(ctx.access, 'slack.send_test', 'day', dayId);
			return openSendChecks(dayId);
		}
	}),
	// Channels zum Import: [{ id, name, private, members }]
	slackChannels: t.field({
		type: 'JSON',
		args: { eventId: t.arg.int({ required: true }) },
		resolve: async (_root, { eventId }, ctx) =>
			channelsOf(await importWorkspace(ctx.access, eventId))
	}),
	// Vorschau des Imports: ImportRow[] (#lib/slackImport)
	slackImportPreview: t.field({
		type: 'JSON',
		args: {
			eventId: t.arg.int({ required: true }),
			channel: t.arg.string({ required: true })
		},
		resolve: async (_root, { eventId, channel }, ctx) =>
			importPreview(eventId, await importWorkspace(ctx.access, eventId), channel)
	}),
	// Pro Person der Auszug für einen Tag, mit dem besten Slack-Treffer zum Namen.
	// Was zu Shuttles dazugeschrieben wird, steht am Shuttle selbst (shuttleDetail).
	buildMessages: t.field({
		type: [MessageRef],
		// changesSince 'test' | 'live': nur Änderungen seit dem letzten Versand dieser Art
		args: {
			dayId: t.arg.int({ required: true }),
			workspace: t.arg.string(),
			changesSince: t.arg.string()
		},
		resolve: async (_root, { dayId, workspace, changesSince }, ctx) => {
			const eventId = await requireOn(ctx.access, 'slack.send_test', 'day', dayId);
			const w = workspaceParam(workspace) ?? workspaceOf((await getEvent(eventId)).project);
			return buildMessagesForDay(
				dayId,
				{ workspace: w, users: await getUsers(w), byEmail: await slackIdsByEmail(w) },
				changesSince === 'test' || changesSince === 'live' ? changesSince : undefined
			);
		}
	})
}));

schemaBuilder.mutationFields((t) => ({
	refreshSlack: t.field({
		extensions: mcpTool({ textArguments: ['workspace'] }),
		type: StatusRef,
		args: { workspace: t.arg.string() },
		resolve: (_root, { workspace }, ctx) => {
			requireSomewhere(ctx.access, 'slack.send_test');
			return refreshSlackData(ws(workspace));
		}
	}),
	// Echter Versand braucht slack.send_live für die Veranstaltung, deren Plan verschickt wird;
	// test (Standard) schickt alles an den Test-Channel des Workspaces.
	// Liefert { message, failed: personId[] }; recipient ist nur der Anzeigename, es zählt slackId.
	sendMessages: t.field({
		type: 'JSON',
		args: {
			eventId: t.arg.int({ required: true }),
			entries: t.arg({ type: [SendEntry], required: true }),
			// Welcher Tag verschickt wird; mit personId/plan je Eintrag merkt sich der Server den Stand
			dayId: t.arg.int({ required: true }),
			test: t.arg.boolean({ defaultValue: true }),
			workspace: t.arg.string()
		},
		resolve: async (_root, { eventId, dayId, entries, test, workspace }, ctx) => {
			const live = test === false;
			requirePermission(ctx.access, live ? 'slack.send_live' : 'slack.send_test', eventId);
			if (entries.length === 0)
				return { message: 'Es sind keine Personen zum Senden ausgewählt.', failed: [] };
			const w = workspaceParam(workspace) ?? workspaceOf((await getEvent(eventId)).project);
			await requireSameEvent('day', dayId, eventId);
			await requirePeopleOfEvent([...new Set(entries.flatMap((e) => e.personId ?? []))], eventId);
			if (live && (await getDay(dayId)).planning)
				error(
					400,
					'Der Tag ist im Planungsmodus. Erst im Ablaufplan sichtbar schalten, dann versenden.'
				);
			const nameOf = new Map((await listPeople(eventId)).map((p) => [p.id, p.name]));
			const results = await sendMessages(
				w,
				entries.map((e) => ({ ...e, personName: nameOf.get(e.personId ?? -1) })),
				!live,
				async ({ personId, plan, slackId, confirmed }) => {
					if (personId != null && plan) await rememberSentPlan(personId, dayId, !live, plan);
					if (live && confirmed && personId != null && slackId)
						await setPersonSlack(personId, w, slackId);
				}
			);
			return {
				message: summarizeSend(results),
				failed: results.filter((r) => !r.ok).map((r) => r.personId)
			};
		}
	}),
	// Die gewählten Mitglieder (Slack-IDs) importieren, auf Wunsch in eine Gruppe. Liefert
	// { created, linked, grouped }.
	importFromSlack: t.field({
		type: 'JSON',
		args: {
			eventId: t.arg.int({ required: true }),
			channel: t.arg.string({ required: true }),
			slackIds: t.arg.stringList({ required: true }),
			groupId: t.arg.int()
		},
		resolve: async (_root, { eventId, channel, slackIds, groupId }, ctx) => {
			const w = await importWorkspace(ctx.access, eventId);
			if (groupId != null) requirePermission(ctx.access, 'groups.edit', eventId);
			return importFromSlack(eventId, w, channel, slackIds, groupId ?? null, ctx.by);
		}
	}),
	// Slack-Konto einer Person bestätigen (von Hand gewählt) oder lösen (slackId leer).
	setPersonSlack: t.field({
		type: 'Boolean',
		args: {
			eventId: t.arg.int({ required: true }),
			personId: t.arg.int({ required: true }),
			workspace: t.arg.string(),
			slackId: t.arg.string()
		},
		resolve: async (_root, { eventId, personId, workspace, slackId }, ctx) => {
			requirePermission(ctx.access, 'slack.send_test', eventId);
			await requirePeopleOfEvent([personId], eventId);
			const w = workspaceParam(workspace) ?? workspaceOf((await getEvent(eventId)).project);
			if (slackId && !(await getUsers(w)).some((u) => u.id === slackId))
				error(400, 'Dieses Slack-Konto gibt es im Workspace nicht.');
			await setPersonSlack(personId, w, slackId || null);
			return true;
		}
	})
}));
