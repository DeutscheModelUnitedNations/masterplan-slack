// Rollen (Bündel von Berechtigungen) und ihre Zuweisungen per E-Mail. Niemand vergibt mehr, als er
// selbst im Geltungsbereich hat (siehe requireCanGrant in services/roles.ts).
import { assertFindFirstExists } from '@m1212e/rumble';
import { db } from '#api/db/db.ts';
import { schemaBuilder } from '#api/rumble.ts';
import { globalAdminEmails } from '#api/services/access.ts';
import { requirePermission, requireSomewhere } from '#api/services/guard.ts';
import {
	createAssignment,
	createAssignments,
	createRole,
	deleteAssignment,
	deleteRole,
	updateRole
} from '#api/services/roles.ts';
import { RoleAssignmentRef, RoleRef } from './objects';

schemaBuilder.queryFields((t) => ({
	roles: t.drizzleField({
		type: [RoleRef],
		resolve: async (query, _root, _args, ctx) =>
			db.query.roles.findMany(
				query({
					...(await ctx.abilities.roles.filter('read')).query.many,
					orderBy: { name: 'asc' }
				})
			)
	}),
	// Nur aus Geltungsbereichen, in denen man roles.manage hat (Leseregel).
	roleAssignments: t.drizzleField({
		type: [RoleAssignmentRef],
		resolve: async (query, _root, _args, ctx) =>
			db.query.roleAssignments.findMany(
				query({
					...(await ctx.abilities.roleAssignments.filter('read')).query.many,
					orderBy: { email: 'asc', id: 'asc' }
				})
			)
	}),
	// Aus ADMIN_EMAILS: haben immer alles, lassen sich in der App nicht entziehen.
	globalAdmins: t.field({
		type: ['String'],
		resolve: (_root, _args, ctx) => {
			requireSomewhere(ctx.access, 'roles.manage');
			return globalAdminEmails();
		}
	})
}));

schemaBuilder.mutationFields((t) => ({
	// Rollen gelten für alle Veranstaltungen - anlegen/ändern daher nur mit roles.manage für alle.
	createRole: t.drizzleField({
		type: RoleRef,
		args: {
			name: t.arg.string({ required: true }),
			permissions: t.arg.stringList({ required: true })
		},
		resolve: async (query, _root, { name, permissions }, ctx) => {
			requirePermission(ctx.access, 'roles.manage');
			const role = await createRole(ctx.access, name, permissions);
			return db.query.roles
				.findFirst(
					query(
						(await ctx.abilities.roles.filter('read')).merge({ where: { id: role.id } }).query
							.single
					)
				)
				.then(assertFindFirstExists);
		}
	}),
	updateRole: t.field({
		type: 'Boolean',
		args: {
			id: t.arg.int({ required: true }),
			name: t.arg.string({ required: true }),
			permissions: t.arg.stringList({ required: true })
		},
		resolve: async (_root, { id, name, permissions }, ctx) => {
			requirePermission(ctx.access, 'roles.manage');
			await updateRole(ctx.access, id, name, permissions);
			return true;
		}
	}),
	deleteRole: t.field({
		type: 'Boolean',
		args: { id: t.arg.int({ required: true }) },
		resolve: async (_root, { id }, ctx) => {
			requirePermission(ctx.access, 'roles.manage');
			await deleteRole(ctx.access, id);
			return true;
		}
	}),
	// editionId: Jahrgang, leer = alle Veranstaltungen. Die Prüfung macht createAssignment.
	createRoleAssignment: t.drizzleField({
		type: RoleAssignmentRef,
		args: {
			email: t.arg.string({ required: true }),
			roleId: t.arg.int({ required: true }),
			editionId: t.arg.int()
		},
		resolve: async (query, _root, { email, roleId, editionId }, ctx) => {
			const row = await createAssignment(ctx.access, email, roleId, editionId ?? null);
			return db.query.roleAssignments
				.findFirst(
					query(
						(await ctx.abilities.roleAssignments.filter('read')).merge({ where: { id: row.id } })
							.query.single
					)
				)
				.then(assertFindFirstExists);
		}
	}),
	// Mehrere E-Mails auf einmal; Antwort { added, existing }.
	createRoleAssignments: t.field({
		type: 'JSON',
		args: {
			emails: t.arg.stringList({ required: true }),
			roleId: t.arg.int({ required: true }),
			editionId: t.arg.int()
		},
		resolve: async (_root, { emails, roleId, editionId }, ctx) => {
			const { added, existing } = await createAssignments(
				ctx.access,
				emails,
				roleId,
				editionId ?? null
			);
			return { added: added.length, existing };
		}
	}),
	deleteRoleAssignment: t.field({
		type: 'Boolean',
		args: { id: t.arg.int({ required: true }) },
		resolve: async (_root, { id }, ctx) => {
			await deleteAssignment(ctx.access, id);
			return true;
		}
	})
}));
