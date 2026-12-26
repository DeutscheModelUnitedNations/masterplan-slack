import { error } from '@sveltejs/kit';
import { requireSomewhere } from '#api/services/guard.ts';
import { fetchGoogleSheet, readWorkbook } from '#api/services/spreadsheet.ts';

// Liest eine hochgeladene .xlsx oder ein freigegebenes Google Sheet und gibt nur die rohen Zellen
// zurück - die Spalten-Zuordnung passiert im Browser.
export async function POST({ request, locals }) {
	requireSomewhere(locals.access, 'data.import');
	const form = await request.formData();
	const file = form.get('file');
	const link = String(form.get('url') ?? '').trim();

	try {
		const data =
			file instanceof File && file.size > 0
				? await file.arrayBuffer()
				: link
					? await fetchGoogleSheet(link)
					: null;
		if (!data) error(400, 'Bitte eine Datei auswählen oder einen Link angeben.');
		return Response.json({ sheets: await readWorkbook(data) });
	} catch (e) {
		if (e instanceof Error) error(400, e.message);
		throw e;
	}
}
