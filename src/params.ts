import { defineParams } from '@sveltejs/kit/params';
import { VIEW_IDS } from '#lib/types.ts';

// Nur bekannte Ansichten als Pfad - alles andere ist ein 404 statt einer leeren Seite.
const matchView = (param: string) => (VIEW_IDS as readonly string[]).includes(param);

export const params = defineParams({
	view: (param) => (matchView(param) ? param : undefined)
});
