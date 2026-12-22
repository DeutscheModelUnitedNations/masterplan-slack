import { eventLabel } from '#lib/types.ts';
import { idParam, requirePermission } from '#api/services/guard.ts';
import { getEvent } from '#api/services/events.ts';
import { error } from '@sveltejs/kit';
import { exportEvent, exportToGoogle } from '#api/services/spreadsheet.ts';

export async function GET({ url, locals }) {
	const eventId = idParam(url.searchParams.get('eventId'), 'eventId');
	requirePermission(locals.access, 'data.export', eventId);
	const event = await getEvent(eventId);

	const filename = `${
		eventLabel(event)
			.replace(/[^\p{L}\p{N} _-]+/gu, '')
			.trim() || 'masterplan'
	}.xlsx`;
	return new Response(await exportEvent(eventId), {
		headers: {
			'content-type': 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet',
			'content-disposition': `attachment; filename="masterplan.xlsx"; filename*=UTF-8''${encodeURIComponent(filename)}`
		}
	});
}

// Export in ein vorhandenes Google Sheet: erst ohne, nach der Rückfrage mit confirmed.
export async function POST({ request, locals }) {
	const {
		eventId: rawId,
		url,
		confirmed
	} = (await request.json().catch(() => ({}))) as Record<string, unknown>;
	const eventId = idParam(rawId, 'eventId');
	requirePermission(locals.access, 'data.export', eventId);
	await getEvent(eventId);
	try {
		return Response.json(
			await exportToGoogle(eventId, String(url ?? '').trim(), confirmed === true)
		);
	} catch (e) {
		if (e instanceof Error) error(400, e.message);
		throw e;
	}
}
