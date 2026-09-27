import { error } from '@sveltejs/kit';
import { requireAdmin } from '$lib/server/auth';
import { listConferences } from '$lib/server/schedule';
import { exportConference } from '$lib/server/spreadsheet';

export async function GET({ url, locals }) {
	requireAdmin(locals);
	const conferenceId = Number(url.searchParams.get('conferenceId'));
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
