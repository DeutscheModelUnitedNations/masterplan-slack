import { error } from '@sveltejs/kit';
import { WORKSPACES, type Workspace } from '#lib/types.ts';

// Optionale Wahl eines anderen Workspaces für genau diese Anfrage; ohne gilt der des Projekts.
export function workspaceParam(value: unknown): Workspace | null {
	if (value == null || value === '') return null;
	if (!WORKSPACES.includes(value as Workspace)) error(400, 'Unbekannter Workspace.');
	return value as Workspace;
}
