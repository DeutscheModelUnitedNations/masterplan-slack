import { drinksWorkbook } from '#api/services/drinks.ts';
import { idParam, requirePermission } from '#api/services/guard.ts';

// Abrechnung der Getränkeliste als Excel-Datei
export async function GET({ url, locals }) {
	const eventId = idParam(url.searchParams.get('eventId'), 'eventId');
	requirePermission(locals.access, 'drinks.manage', eventId);
	return new Response(await drinksWorkbook(eventId), {
		headers: {
			'content-type': 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet',
			'content-disposition': `attachment; filename="getraenke.xlsx"; filename*=UTF-8''Getr%C3%A4nke.xlsx`
		}
	});
}
