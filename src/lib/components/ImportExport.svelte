<script lang="ts">
	import { impersonationHeader } from '#lib/api/client.ts';
	import { change } from '#lib/api/raw.ts';
	import { timeLabel, type Group, type Person } from '#lib/types.ts';
	import { count } from '#lib/utils/count.ts';
	import { errorMessage } from '#lib/api/call.ts';
	import {
		HEAD_FIELDS,
		HEAD_FIELD_LABELS,
		guessDayMapping,
		guessRole,
		parseDaySheet,
		parseGroupsSheet,
		parseLocationsSheet,
		parsePeopleSheet,
		personColumns,
		type DaySheetMapping,
		type ImportPayload,
		type ImportResult,
		type ImportSummary,
		type RawSheet,
		type SheetRole
	} from '#lib/import.ts';

	let {
		eventId,
		eventName,
		people,
		groups,
		googleAccount,
		canImport,
		canExport,
		onImported
	}: {
		eventId: number | null;
		eventName: string;
		people: Person[];
		groups: Group[];
		googleAccount: string | null;
		canImport: boolean;
		canExport: boolean;
		onImported: () => void;
	} = $props();

	const ROLE_LABELS: Record<SheetRole, string> = {
		day: 'Tag',
		groups: 'Gruppen',
		locations: 'Orte',
		people: 'Personen',
		ignore: 'Ignorieren'
	};

	let showModal = $state(false);
	let file = $state<FileList | null>(null);
	let link = $state('');
	let reading = $state(false);
	let importing = $state(false);
	let errorMsg = $state<string | null>(null);
	let summary = $state<ImportSummary | null>(null);
	// Was ein Ersetzen verlöre - gespeichert wird erst nach Bestätigung
	let losses = $state<string[]>([]);

	// ---- Export nach Google Sheets ----
	let showGoogle = $state(false);
	let googleLink = $state('');
	let googleBusy = $state(false);
	let googleError = $state<string | null>(null);
	let target = $state<{ name: string; isPublic: boolean; written: boolean } | null>(null);

	function openGoogle() {
		googleError = null;
		target = null;
		showGoogle = true;
	}

	async function exportGoogle(confirmed: boolean) {
		googleBusy = true;
		googleError = null;
		try {
			const res = await fetch('/api/export', {
				method: 'POST',
				headers: { 'content-type': 'application/json', ...impersonationHeader() },
				body: JSON.stringify({ eventId, url: googleLink, confirmed })
			});
			const data = await res.json();
			if (!res.ok) throw new Error(data.message ?? 'Export fehlgeschlagen.');
			target = data;
		} catch (e) {
			googleError = e instanceof Error ? e.message : 'Export fehlgeschlagen.';
		} finally {
			googleBusy = false;
		}
	}

	let sheets = $state<RawSheet[]>([]);
	let configs = $state<{ role: SheetRole; mapping: DaySheetMapping; open: boolean }[]>([]);
	let replaceExistingDays = $state(true);

	function openModal() {
		file = null;
		link = '';
		sheets = [];
		configs = [];
		errorMsg = null;
		summary = null;
		losses = [];
		showModal = true;
	}

	async function readSource() {
		reading = true;
		errorMsg = null;
		try {
			const form = new FormData();
			if (file?.[0]) form.append('file', file[0]);
			else form.append('url', link.trim());
			const res = await fetch('/api/import/read', { method: 'POST', body: form });
			const data = await res.json();
			if (!res.ok) throw new Error(data.message ?? 'Einlesen fehlgeschlagen.');
			sheets = data.sheets;
			configs = sheets.map((sheet) => ({
				role: sheet.rows.length === 0 ? 'ignore' : guessRole(sheet.name),
				mapping: guessDayMapping(sheet),
				open: false
			}));
		} catch (e) {
			errorMsg = e instanceof Error ? e.message : 'Einlesen fehlgeschlagen.';
		} finally {
			reading = false;
		}
	}

	function changeHeaderRow(i: number, rowNumber: number) {
		const { label, date } = configs[i].mapping;
		configs[i].mapping = { ...guessDayMapping(sheets[i], Math.max(0, rowNumber - 1)), label, date };
	}

	function columnLetter(i: number): string {
		let s = '';
		for (let n = i + 1; n > 0; n = Math.floor((n - 1) / 26))
			s = String.fromCharCode(65 + ((n - 1) % 26)) + s;
		return s;
	}

	// Gruppen aus Mapping-Blaettern plus die schon vorhandenen Gruppen der Konferenz,
	// damit die Gruppen-Spalte im Tagesblatt beide kennt.
	let importGroups = $derived.by(() => {
		const fromSheets = sheets.flatMap((s, i) =>
			configs[i]?.role === 'groups' ? parseGroupsSheet(s) : []
		);
		const names = new Map(people.map((p) => [p.id, p.name]));
		const existing = groups.map((g) => ({
			name: g.name,
			people: g.personIds.map((id) => names.get(id)).filter((n): n is string => !!n)
		}));
		// Die Tabelle gilt: bei gleichem Namen gewinnt der spätere Eintrag.
		return [...existing, ...fromSheets];
	});

	let parsedDays = $derived(
		sheets.map((s, i) =>
			configs[i]?.role === 'day' ? parseDaySheet(s, configs[i].mapping, importGroups) : null
		)
	);

	let payload = $derived<ImportPayload>({
		days: parsedDays.filter((d) => d != null).map((d) => d.day),
		groups: sheets.flatMap((s, i) => (configs[i]?.role === 'groups' ? parseGroupsSheet(s) : [])),
		locations: sheets.flatMap((s, i) =>
			configs[i]?.role === 'locations' ? parseLocationsSheet(s) : []
		),
		people: sheets.flatMap((s, i) => (configs[i]?.role === 'people' ? parsePeopleSheet(s) : [])),
		replaceExistingDays
	});

	let newPeopleCount = $derived.by(() => {
		const known = new Set(people.map((p) => p.name.trim().toLowerCase()));
		const incoming = new Set<string>();
		payload.people.forEach((p) => incoming.add(p.name.trim().toLowerCase()));
		payload.groups.forEach((g) => g.people.forEach((n) => incoming.add(n.trim().toLowerCase())));
		payload.days.forEach((d) =>
			d.items.forEach((it) => it.people.forEach((n) => incoming.add(n.trim().toLowerCase())))
		);
		return [...incoming].filter((n) => !known.has(n)).length;
	});

	let totalItems = $derived(payload.days.reduce((sum, d) => sum + d.items.length, 0));

	// Geänderte Auswahl: die Rückfrage gilt nicht mehr.
	$effect(() => {
		payload;
		losses = [];
	});

	async function doImport() {
		if (!eventId) return;
		importing = true;
		errorMsg = null;
		try {
			const id = eventId;
			const result = await change<ImportResult>('importMasterplan', {
				eventId: id,
				payload: { ...$state.snapshot(payload), confirmed: losses.length > 0 }
			});
			if ('losses' in result) {
				losses = result.losses;
				return;
			}
			summary = result.summary;
			onImported();
		} catch (e) {
			errorMsg = errorMessage(e, 'Import fehlgeschlagen.');
		} finally {
			importing = false;
		}
	}
</script>

{#if eventId}
	<section class="mt-4 flex flex-col gap-5" data-tour="masterplan">
		<h2 class="section-title">Masterplan von {eventName}</h2>
		<div class="grid gap-x-10 gap-y-6 md:grid-cols-2">
			{#if canImport}
				<div class="flex flex-col items-start gap-3">
					<h3 class="font-bold">Importieren</h3>
					<p class="text-base-content/75 max-w-prose text-sm">
						Aus einer Excel-Datei oder einem Google Sheet: ein Blatt pro Tag, danach eine Spalte pro
						Person. Vor dem Speichern siehst du eine Vorschau.
					</p>
					<button class="btn btn-outline btn-sm" onclick={openModal}>Import starten</button>
				</div>
			{/if}
			{#if canExport}
				<div class="flex flex-col items-start gap-3">
					<h3 class="font-bold">Exportieren</h3>
					<p class="text-base-content/75 max-w-prose text-sm">
						Im selben Aufbau wie der Import. Die Datei taugt also auch als Vorlage für die nächste
						Veranstaltung.
					</p>
					<div class="flex flex-wrap gap-2">
						<a class="btn btn-outline btn-sm" href="/api/export?eventId={eventId}" download>
							Excel-Datei herunterladen
						</a>
						<button class="btn btn-outline btn-sm" onclick={openGoogle}>
							In ein Google Sheet schreiben
						</button>
					</div>
				</div>
			{/if}
		</div>
	</section>
{/if}

{#if showModal}
	<div class="modal modal-open">
		<div class="modal-box max-w-4xl">
			<h3 class="font-bold text-lg mb-1">Masterplan importieren</h3>
			<p class="text-sm text-base-content/60 mb-4">
				Ziel: <strong>{eventName}</strong>. Personen, Orte und Gruppen werden über den Namen
				zugeordnet und fehlende automatisch angelegt.
			</p>

			{#if summary}
				<div class="alert alert-success">
					<i class="ph-fill ph-check-circle"></i>
					<div>
						<div class="font-semibold">Import abgeschlossen</div>
						<div class="text-sm">
							{count(summary.days, 'Tag', 'Tage')} mit {count(
								summary.items,
								'Programmpunkt',
								'Programmpunkten'
							)} angelegt{#if summary.replacedDays > 0},
								{count(summary.replacedDays, 'alter Tag', 'alte Tage')} ersetzt{/if}. Neu: {count(
								summary.newPeople,
								'Person',
								'Personen'
							)}, {count(summary.newLocations, 'Ort', 'Orte')}, {count(
								summary.newGroups,
								'Gruppe',
								'Gruppen'
							)}.
							{#if summary.ambiguousLocations.length}
								<br />Diese Orte gibt es mehrfach, bitte die Zuordnung prüfen: {summary.ambiguousLocations.join(
									', '
								)}.
							{/if}
							{#if summary.unknownVehicles.length}
								<br />Diese Fahrzeuge gibt es hier nicht, die Fahrten haben noch keins: {summary.unknownVehicles.join(
									', '
								)}.
							{/if}
						</div>
					</div>
				</div>
				<div class="modal-action">
					<button class="btn btn-primary" onclick={() => (showModal = false)}>Fertig</button>
				</div>
			{:else}
				<!-- Quelle -->
				<div class="grid grid-cols-1 md:grid-cols-[1fr_auto_1fr] gap-3 items-end">
					<fieldset class="fieldset">
						<legend class="fieldset-legend">Excel-Datei (.xlsx)</legend>
						<input
							type="file"
							accept=".xlsx"
							class="file-input file-input-bordered file-input-sm w-full"
							bind:files={file}
						/>
					</fieldset>
					<span class="text-sm text-base-content/60 pb-2 text-center">oder</span>
					<fieldset class="fieldset">
						<legend class="fieldset-legend">Google-Sheets-Link</legend>
						<input
							class="input input-bordered input-sm w-full"
							placeholder="https://docs.google.com/spreadsheets/d/…"
							bind:value={link}
							disabled={!!file?.length}
						/>
					</fieldset>
				</div>
				<p class="text-xs text-base-content/60 mt-1">
					{#if googleAccount}
						Für einen Link das Sheet für <span class="font-bold select-all">{googleAccount}</span> freigeben
						(Lesezugriff reicht) – oder für „Jeder mit dem Link“.
					{:else}
						Ein Link funktioniert nur, wenn das Sheet für „Jeder mit dem Link“ freigegeben ist.
					{/if}
					Sonst in Google Sheets über Datei → Herunterladen → Microsoft Excel (.xlsx) exportieren und
					hochladen.
				</p>
				<button
					class="btn btn-outline btn-sm mt-2"
					onclick={readSource}
					disabled={reading || (!file?.length && !link.trim())}
				>
					{#if reading}<span class="loading loading-spinner loading-xs"></span>{:else}<i
							class="ph-duotone ph-table"
						></i>{/if}
					Einlesen
				</button>

				{#if errorMsg}
					<div class="alert alert-error mt-3 text-sm">{errorMsg}</div>
				{/if}

				<!-- Blaetter -->
				{#if sheets.length > 0}
					<div class="divider my-2"></div>
					<div class="flex flex-col gap-2">
						{#each sheets as sheet, i (i)}
							{@const config = configs[i]}
							{@const parsed = parsedDays[i]}
							<div class="border border-base-300 p-3">
								<div class="flex flex-wrap items-center gap-2">
									<span class="font-semibold min-w-32">{sheet.name}</span>
									<select class="select select-bordered select-xs w-auto" bind:value={config.role}>
										{#each Object.entries(ROLE_LABELS) as [value, label] (value)}
											<option {value}>{label}</option>
										{/each}
									</select>
									{#if config.role === 'day'}
										<input
											class="input input-bordered input-xs w-44"
											bind:value={config.mapping.label}
											aria-label="Tagesname"
										/>
										<input
											type="date"
											class="input input-bordered input-xs w-36"
											bind:value={config.mapping.date}
											aria-label="Datum"
										/>
										{#if parsed}
											<span class="text-xs text-base-content/60">
												{count(parsed.day.items.length, 'Programmpunkt', 'Programmpunkte')}, {count(
													personColumns(sheet, config.mapping).length,
													'Person',
													'Personen'
												)}
												{#if parsed.skippedRows > 0}· {count(parsed.skippedRows, 'Zeile', 'Zeilen')} ohne
													Titel übersprungen{/if}
											</span>
											{#if parsed.unknownColumns.length}<span class="text-caution text-xs">
													Nicht übernommen: {parsed.unknownColumns.map((c) => `„${c}“`).join(', ')}
												</span>{/if}
										{/if}
										<button
											class="btn btn-ghost btn-xs ml-auto"
											onclick={() => (config.open = !config.open)}
										>
											Spalten <i class="ph-bold {config.open ? 'ph-caret-up' : 'ph-caret-down'}"
											></i>
										</button>
									{:else if config.role === 'groups'}
										<span class="text-xs text-base-content/60">
											{count(parseGroupsSheet(sheet).length, 'Gruppe', 'Gruppen')} (Spalte A: Name, B:
											Personen mit ; getrennt)
										</span>
									{:else if config.role === 'locations'}
										<span class="text-xs text-base-content/60">
											{count(parseLocationsSheet(sheet).length, 'Ort', 'Orte')} (Name, Lat, Lng, Übergeordnet)
										</span>
									{:else if config.role === 'people'}
										<span class="text-xs text-base-content/60">
											{count(parsePeopleSheet(sheet).length, 'Person', 'Personen')} (Name, E-Mail, Anwesenheit)
										</span>
									{/if}
								</div>

								{#if config.role === 'day' && config.open}
									{@const header = sheet.rows[config.mapping.headerRow] ?? []}
									<div class="grid grid-cols-2 sm:grid-cols-4 gap-2 mt-3">
										<fieldset class="fieldset py-0">
											<legend class="fieldset-legend text-xs">Zeile mit den Überschriften</legend>
											<input
												type="number"
												min="1"
												class="input input-bordered input-xs"
												value={config.mapping.headerRow + 1}
												onchange={(e) =>
													changeHeaderRow(i, Number((e.target as HTMLInputElement).value))}
											/>
										</fieldset>
										{#each HEAD_FIELDS as field (field)}
											<fieldset class="fieldset py-0">
												<legend class="fieldset-legend text-xs">{HEAD_FIELD_LABELS[field]}</legend>
												<select
													class="select select-bordered select-xs"
													bind:value={config.mapping.columns[field]}
												>
													<option value={null}>–</option>
													{#each header as cell, c (c)}
														<option value={c}>{columnLetter(c)}: {cell || '(leer)'}</option>
													{/each}
												</select>
											</fieldset>
										{/each}
										<fieldset class="fieldset py-0">
											<legend class="fieldset-legend text-xs">Erste Person</legend>
											<select
												class="select select-bordered select-xs"
												bind:value={config.mapping.firstPersonCol}
											>
												<option value={null}>–</option>
												{#each header as cell, c (c)}
													<option value={c}>{columnLetter(c)}: {cell || '(leer)'}</option>
												{/each}
											</select>
										</fieldset>
									</div>

									{#if parsed && parsed.day.items.length > 0}
										<div class="overflow-x-auto mt-3 max-h-56">
											<table class="table table-xs">
												<thead>
													<tr><th>Zeit</th><th>Programmpunkt</th><th>Ort</th><th>Personen</th></tr>
												</thead>
												<tbody>
													{#each parsed.day.items.slice(0, 8) as item, k (k)}
														<tr>
															<td class="whitespace-nowrap tabular-nums">{timeLabel(item)}</td>
															<td>{item.title}</td>
															<td>{item.location ?? ''}</td>
															<td class="text-base-content/60">
																{item.people.length > 3
																	? `${item.people.slice(0, 3).join(', ')} +${item.people.length - 3}`
																	: item.people.join(', ')}
															</td>
														</tr>
													{/each}
												</tbody>
											</table>
											{#if parsed.day.items.length > 8}
												<p class="text-xs text-base-content/60 mt-1">
													… und {parsed.day.items.length - 8} weitere
												</p>
											{/if}
										</div>
									{/if}
								{/if}
							</div>
						{/each}
					</div>

					<label class="label cursor-pointer justify-start gap-2 mt-3">
						<input
							type="checkbox"
							class="checkbox checkbox-sm"
							bind:checked={replaceExistingDays}
						/>
						<span class="label-text text-sm">
							Vorhandene Tage mit gleichem Namen ersetzen (statt doppelt anzulegen)
						</span>
					</label>

					{#if losses.length}
						<div role="alert" class="alert alert-warning mt-3 text-sm">
							<div>
								<p class="font-semibold">Noch nichts importiert. Beim Ersetzen geht verloren:</p>
								<ul class="mt-1 list-inside list-disc">
									{#each losses as loss, k (k)}<li>{loss}</li>{/each}
								</ul>
							</div>
						</div>
					{/if}

					<div class="modal-action items-center">
						<span class="text-sm text-base-content/60 mr-auto">
							{count(payload.days.length, 'Tag', 'Tage')}, {count(
								totalItems,
								'Programmpunkt',
								'Programmpunkte'
							)}, {count(newPeopleCount, 'neue Person', 'neue Personen')}
						</span>
						<button class="btn" onclick={() => (showModal = false)}>Abbrechen</button>
						<button
							class="btn btn-primary"
							onclick={doImport}
							disabled={importing ||
								(totalItems === 0 &&
									payload.people.length === 0 &&
									payload.groups.length === 0 &&
									payload.locations.length === 0)}
						>
							{#if importing}<span class="loading loading-spinner loading-sm"></span>{/if}
							{losses.length ? 'Trotzdem importieren' : 'Importieren'}
						</button>
					</div>
				{:else}
					<div class="modal-action">
						<button class="btn" onclick={() => (showModal = false)}>Abbrechen</button>
					</div>
				{/if}
			{/if}
		</div>
		<button class="modal-backdrop" onclick={() => (showModal = false)} aria-label="Schließen"
		></button>
	</div>
{/if}

{#if showGoogle}
	<div class="modal modal-open">
		<div class="modal-box">
			<h3 class="mb-1 text-lg font-bold">In Google Sheet exportieren</h3>
			{#if !googleAccount}
				<p class="text-sm">
					Dafür muss am Server ein Google-Service-Account eingerichtet sein (<code>
						GOOGLEAUTH_EMAIL
					</code>
					und <code>GOOGLEAUTH_SECRET</code>). Bis dahin: als Excel exportieren und in Google Sheets
					über Datei → Importieren hochladen.
				</p>
			{:else if target?.written}
				<div role="status" class="alert alert-success text-sm">
					<i class="ph-fill ph-check-circle"></i> „{target.name}“ enthält jetzt den Stand von {eventName}.
				</div>
			{:else}
				<p class="text-base-content/60 text-sm">
					Das Sheet für <span class="font-bold select-all">{googleAccount}</span> mit
					<strong>Bearbeitungszugriff</strong> freigeben und den Link einfügen.
				</p>
				<fieldset class="fieldset">
					<legend class="fieldset-legend">Google-Sheets-Link</legend>
					<input
						class="input input-bordered w-full"
						placeholder="https://docs.google.com/spreadsheets/d/…"
						bind:value={googleLink}
						oninput={() => (target = null)}
					/>
				</fieldset>
				{#if target}
					<div role="alert" class="alert alert-warning text-sm">
						<div>
							<p>
								<strong>Alle Blätter in „{target.name}“ werden ersetzt</strong> durch den Stand von {eventName}.
							</p>
							{#if target.isPublic}
								<p class="mt-1">
									Achtung: Das Sheet ist für „Jeder mit dem Link“ freigegeben. Damit wären alle
									Namen und E-Mail-Adressen offen einsehbar.
								</p>
							{/if}
						</div>
					</div>
				{/if}
				{#if googleError}<div role="alert" class="alert alert-error text-sm">
						{googleError}
					</div>{/if}
			{/if}
			<div class="modal-action">
				<button class="btn" onclick={() => (showGoogle = false)}>
					{target?.written || !googleAccount ? 'Schließen' : 'Abbrechen'}
				</button>
				{#if googleAccount && !target?.written}
					<button
						class="btn {target ? 'btn-error' : 'btn-primary'}"
						onclick={() => exportGoogle(target != null)}
						disabled={googleBusy || !googleLink.trim()}
					>
						{#if googleBusy}<span class="loading loading-spinner loading-sm"></span>{/if}
						{target ? 'Inhalt ersetzen' : 'Sheet prüfen'}
					</button>
				{/if}
			</div>
		</div>
		<button class="modal-backdrop" onclick={() => (showGoogle = false)} aria-label="Schließen"
		></button>
	</div>
{/if}
