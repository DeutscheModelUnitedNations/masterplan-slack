import type { ParamMatcher } from '@sveltejs/kit';
import { VIEW_IDS } from '$lib/types';

// Nur bekannte Ansichten als Pfad - alles andere ist ein 404 statt einer leeren Seite.
export const match = ((param: string) =>
	(VIEW_IDS as readonly string[]).includes(param)) satisfies ParamMatcher;
