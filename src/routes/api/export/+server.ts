import { eventLabel } from '$lib/types';
import { idParam, requirePermission } from '$api/services/guard';
import { getEvent } from '$api/services/events';
import { exportEvent } from '$api/services/spreadsheet';

export async function GET({ url, locals }) {
	const eventId = idParam(url.searchParams.get('eventId'), 'eventId');
	requirePermission(locals.access, 'data.export', eventId);
	const event = await getEvent(eventId);

	const filename = `${eventLabel(event).replace(/[^\p{L}\p{N} _-]+/gu, '').trim() || 'masterplan'}.xlsx`;
	return new Response(await exportEvent(eventId), {
		headers: {
			'content-type': 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet',
			'content-disposition': `attachment; filename="masterplan.xlsx"; filename*=UTF-8''${encodeURIComponent(filename)}`
		}
	});
}
