// Slack: Status, Nutzerliste, Nachrichten bauen und versenden. Der Workspace folgt dem Projekt der
// Veranstaltung; die Seite schickt ihn mit (von Hand gewählt gilt er nur für die Anfrage).
import type { MessageEntry, SlackStatus, SlackUser } from '$lib/types';
import { workspaceOf } from '$lib/types';
import { schemaBuilder } from '$api/rumble';
import { getEvent } from '$api/services/events';
import { requireOn, requirePermission, requireSomewhere } from '$api/services/guard';
import { buildMessagesForDay } from '$api/services/schedule';
import { getStatus, getUsers, refreshSlackData, sendMessages, summarizeSend } from '$api/services/slack';
import { workspaceParam } from '$api/services/slackParams';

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
	fields: (t) => ({ id: t.exposeString('id'), realName: t.exposeString('realName') })
});
const MessageRef = schemaBuilder.objectRef<MessageEntry>('MessageEntry').implement({
	fields: (t) => ({
		personName: t.exposeString('personName'),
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
	fields: (t) => ({ recipient: t.string({ required: true }), text: t.string({ required: true }) })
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
	// Pro Person der Auszug für einen Tag, mit dem besten Slack-Treffer zum Namen.
	// Was zu Shuttles dazugeschrieben wird, steht am Shuttle selbst (shuttleDetail).
	buildMessages: t.field({
		type: [MessageRef],
		args: { dayId: t.arg.int({ required: true }), workspace: t.arg.string() },
		resolve: async (_root, { dayId, workspace }, ctx) => {
			const eventId = await requireOn(ctx.access, 'slack.send_test', 'day', dayId);
			const w = workspaceParam(workspace) ?? workspaceOf((await getEvent(eventId)).project);
			return buildMessagesForDay(dayId, await getUsers(w));
		}
	})
}));

schemaBuilder.mutationFields((t) => ({
	refreshSlack: t.field({
		type: StatusRef,
		args: { workspace: t.arg.string() },
		resolve: (_root, { workspace }, ctx) => {
			requireSomewhere(ctx.access, 'slack.send_test');
			return refreshSlackData(ws(workspace));
		}
	}),
	// Echter Versand braucht slack.send_live für die Veranstaltung, deren Plan verschickt wird;
	// test (Standard) schickt alles an den Test-Channel des Workspaces.
	sendMessages: t.field({
		type: 'String',
		args: {
			eventId: t.arg.int({ required: true }),
			entries: t.arg({ type: [SendEntry], required: true }),
			test: t.arg.boolean({ defaultValue: true }),
			workspace: t.arg.string()
		},
		resolve: async (_root, { eventId, entries, test, workspace }, ctx) => {
			const live = test === false;
			requirePermission(ctx.access, live ? 'slack.send_live' : 'slack.send_test', eventId);
			if (entries.length === 0) return 'Es sind keine Empfänger zum Senden ausgewählt.';
			const w = workspaceParam(workspace) ?? workspaceOf((await getEvent(eventId)).project);
			return summarizeSend(await sendMessages(w, entries, !live));
		}
	})
}));
