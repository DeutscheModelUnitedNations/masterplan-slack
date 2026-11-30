import { error } from '@sveltejs/kit';
import { conferenceIdParam, requirePermission } from '$lib/server/auth';
import { listConferences } from '$lib/server/schedule';
import { exportConference } from '$lib/server/spreadsheet';

export async function GET({ url, locals }) {
	const conferenceId = conferenceIdParam(url.searchParams.get('conferenceId'));
	requirePermission(locals, 'data.export', conferenceId);
	const conference = (await listConferences()).find((c) => c.id === conferenceId);
	if (!conference) error(404, 'Konferenz nicht gefunden.');

	const filename = `${conference.name.replace(/[^\p{L}\p{N} _-]+/gu, '').trim() || 'masterplan'}.xlsx`;
	return new Response(await exportConference(conferenceId), {
		headers: {
			'content-type': 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet',
			'content-disposition': `attachment; filename="masterplan.xlsx"; filename*=UTF-8''${encodeURIComponent(filename)}`
		}
	});
}
