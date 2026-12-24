// Getränkeliste: eigene Striche unter „Meine Getränke“ (ohne Recht, nur für Eingetragene) und Verwaltung.
// Bewusst nicht für KI-Assistenten freigegeben.
import { error } from '@sveltejs/kit';
import { schemaBuilder, type ApiContext } from '#api/rumble.ts';
import {
	addStroke,
	deleteDrink,
	drinkList,
	eventOfDrink,
	myDrinks,
	removeStroke,
	saveDrink,
	setDrinksClosed
} from '#api/services/drinks.ts';
import { requirePermission } from '#api/services/guard.ts';

const ownOnly = (ctx: ApiContext) => {
	if (ctx.impersonated) error(403, 'Striche macht nur die Person selbst.');
};

schemaBuilder.queryFields((t) => ({
	// JSON MyDrinks (#lib/drinks), null = steht nicht in der Veranstaltung. Nennt die Namen des Jahrgangs
	// (ohne E-Mail), weil man auch für andere Striche macht.
	myDrinks: t.field({
		type: 'JSON',
		nullable: true,
		args: { eventId: t.arg.int({ required: true }) },
		resolve: (_root, { eventId }, ctx) => myDrinks(ctx.email, eventId)
	}),
	// JSON DrinkList (#lib/drinks)
	drinkList: t.field({
		type: 'JSON',
		args: { eventId: t.arg.int({ required: true }) },
		resolve: (_root, { eventId }, ctx) => {
			requirePermission(ctx.access, 'drinks.manage', eventId);
			return drinkList(eventId);
		}
	})
}));

schemaBuilder.mutationFields((t) => ({
	// personId weggelassen = für sich selbst; liefert die id des Strichs
	addDrinkStroke: t.field({
		type: 'Int',
		args: { drinkId: t.arg.int({ required: true }), personId: t.arg.int() },
		resolve: (_root, { drinkId, personId }, ctx) => {
			ownOnly(ctx);
			return addStroke(ctx.email, drinkId, personId ?? null);
		}
	}),
	removeDrinkStroke: t.field({
		type: 'Boolean',
		args: { id: t.arg.int({ required: true }) },
		resolve: async (_root, { id }, ctx) => {
			ownOnly(ctx);
			await removeStroke(ctx.email, id);
			return true;
		}
	}),
	// id weggelassen = neue Sorte
	saveDrink: t.field({
		type: 'Int',
		args: {
			eventId: t.arg.int({ required: true }),
			id: t.arg.int(),
			name: t.arg.string({ required: true }),
			free: t.arg.boolean({ required: true }),
			priceCents: t.arg.int(),
			available: t.arg.boolean({ required: true })
		},
		resolve: async (_root, { eventId, id, priceCents, ...input }, ctx) => {
			requirePermission(ctx.access, 'drinks.manage', eventId);
			if (id && (await eventOfDrink(id)) !== eventId)
				error(400, 'Diese Sorte gehört zu einer anderen Veranstaltung.');
			return saveDrink(eventId, id ?? null, { ...input, priceCents: priceCents ?? null });
		}
	}),
	deleteDrink: t.field({
		type: 'Boolean',
		args: { id: t.arg.int({ required: true }) },
		resolve: async (_root, { id }, ctx) => {
			requirePermission(ctx.access, 'drinks.manage', await eventOfDrink(id));
			await deleteDrink(id);
			return true;
		}
	}),
	setDrinksClosed: t.field({
		type: 'Boolean',
		args: { eventId: t.arg.int({ required: true }), closed: t.arg.boolean({ required: true }) },
		resolve: async (_root, { eventId, closed }, ctx) => {
			requirePermission(ctx.access, 'drinks.manage', eventId);
			await setDrinksClosed(eventId, closed);
			return true;
		}
	})
}));
