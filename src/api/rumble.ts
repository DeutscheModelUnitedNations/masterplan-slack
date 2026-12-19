import { rumble } from '@m1212e/rumble';
import { db, schema } from './db/db';
import { context } from './context';

export const { abilityBuilder, schemaBuilder, object, query, enum_, createYoga, clientCreator } =
	rumble({
		db,
		schema,
		context,
		actions: ['read', 'update', 'delete'],
		// Masterpläne haben höchstens ein paar hundert Personen; stilles Abschneiden wäre ein Fehler.
		defaultLimit: 5000
	});

export type ApiContext = (typeof schemaBuilder)['$inferSchemaTypes']['Context'];
