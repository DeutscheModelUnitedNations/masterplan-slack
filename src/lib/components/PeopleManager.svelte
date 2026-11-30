<script lang="ts">
	import type { Person } from '$lib/types';
	import { expectedLocalPart, nameSimilarity } from '$lib/matching';

	let {
		people,
		conferenceId,
		canEdit,
		reload
	}: { people: Person[]; conferenceId: number | null; canEdit: boolean; reload: () => void } = $props();

	let newName = $state('');
	let newEmail = $state('');
	let saving = $state(false);
	// Sobald die E-Mail manuell angefasst wurde, nicht mehr durch den Namens-Vorschlag ueberschreiben.
	let emailTouched = $state(false);

	let editingId = $state<number | null>(null);
	let editName = $state('');
	let editEmail = $state('');

	$effect(() => {
		if (emailTouched) return;
		const local = expectedLocalPart(newName);
		newEmail = local ? `${local}@dmun.de` : '';
	});

	// Einfache Formatpruefung, kein Anspruch auf vollstaendige RFC5322-Konformitaet -
	// soll nur Tippfehler abfangen. E-Mail ist optional, ein leeres Feld ist also gueltig.
	const EMAIL_RE = /^[^\s@]+@[^\s@]+\.[^\s@]+$/;
	function isValidEmail(value: string): boolean {
		return value.trim() === '' || EMAIL_RE.test(value.trim());
	}

	let newEmailValid = $derived(isValidEmail(newEmail));
	let editEmailValid = $derived(isValidEmail(editEmail));

	async function addPerson() {
		if (!newName.trim() || !conferenceId || !newEmailValid) return;
		saving = true;
		await fetch('/api/people', {
			method: 'POST',
			headers: { 'content-type': 'application/json' },
			body: JSON.stringify({ conferenceId, name: newName.trim(), email: newEmail.trim() || null })
		});
		newName = '';
		newEmail = '';
		emailTouched = false;
		saving = false;
		reload();
	}

	function startEdit(p: Person) {
		editingId = p.id;
		editName = p.name;
		editEmail = p.email ?? '';
	}

	async function saveEdit() {
		if (editingId == null || !editEmailValid) return;
		await fetch(`/api/people/${editingId}`, {
			method: 'PATCH',
			headers: { 'content-type': 'application/json' },
			body: JSON.stringify({ name: editName.trim(), email: editEmail.trim() || null })
		});
		editingId = null;
		reload();
	}

	// ---- Zusammenführen (doppelt angelegte Person, z.B. Tippfehler im Import) ----
	let mergingId = $state<number | null>(null);
	let mergeIntoId = $state<number | null>(null);
	let mergeError = $state('');
	// Ähnlichste Namen zuerst - der Doppelgänger steht so meist ganz oben und ist vorausgewählt.
	const mergeCandidates = $derived.by(() => {
		const source = people.find((p) => p.id === mergingId);
		if (!source) return [];
		return people
			.filter((p) => p.id !== source.id)
			.map((p) => ({ ...p, score: nameSimilarity(source.name, p.name) }))
			.sort((a, b) => b.score - a.score);
	});

	function startMerge(p: Person) {
		mergingId = p.id;
		mergeError = '';
		editingId = null;
		mergeIntoId = mergeCandidates[0]?.id ?? null;
	}

	async function confirmMerge() {
		const source = people.find((p) => p.id === mergingId);
		const target = people.find((p) => p.id === mergeIntoId);
		if (!source || !target) return;
		if (!confirm(`„${source.name}“ in „${target.name}“ zusammenführen? Einteilungen und Gruppen gehen auf „${target.name}“ über, „${source.name}“ wird gelöscht.`)) return;
		const res = await fetch(`/api/people/${source.id}/merge`, {
			method: 'POST',
			headers: { 'content-type': 'application/json' },
			body: JSON.stringify({ intoId: target.id })
		});
		if (!res.ok) {
			mergeError = (await res.json().catch(() => null))?.message ?? 'Zusammenführen fehlgeschlagen.';
			return;
		}
		mergingId = null;
		reload();
	}

	async function removePerson(id: number) {
		if (!confirm('Person wirklich löschen? Zuordnungen im Zeitplan gehen dabei verloren.')) return;
		await fetch(`/api/people/${id}`, { method: 'DELETE' });
		reload();
	}
</script>

<div class="flex flex-col">
	<div class="flex flex-col gap-4">

		<div class="flex flex-col gap-2 max-h-72 overflow-auto">
			{#each people as p (p.id)}
				<div class="flex items-center gap-2 text-sm">
					{#if editingId === p.id}
						<input class="input input-bordered input-sm flex-1" bind:value={editName} />
						<input
							class="input input-bordered input-sm flex-1 {editEmailValid ? '' : 'input-error'}"
							placeholder="E-Mail (optional)"
							bind:value={editEmail}
						/>
						<button
							class="btn btn-primary btn-xs"
							onclick={saveEdit}
							disabled={!editEmailValid}
							aria-label="Speichern"
						>
							<i class="fa-solid fa-check"></i>
						</button>
						<button class="btn btn-ghost btn-xs" onclick={() => (editingId = null)} aria-label="Abbrechen">
							<i class="fa-solid fa-xmark"></i>
						</button>
					{:else}
						<span class="flex-1 truncate">{p.name}</span>
						<span class="text-xs text-base-content/50 truncate">{p.email ?? ''}</span>
						{#if canEdit}
							<button
								class="btn btn-ghost btn-xs"
								onclick={() => startMerge(p)}
								aria-label="Mit anderer Person zusammenführen"
								title="Mit anderer Person zusammenführen"
							>
								<i class="fa-solid fa-code-merge"></i>
							</button>
							<button class="btn btn-ghost btn-xs" onclick={() => startEdit(p)} aria-label="Bearbeiten">
								<i class="fa-solid fa-pen"></i>
							</button>
							<button
								class="btn btn-ghost btn-xs text-error"
								onclick={() => removePerson(p.id)}
								aria-label="Löschen"
							>
								<i class="fa-solid fa-trash"></i>
							</button>
						{/if}
					{/if}
				</div>
				{#if mergingId === p.id}
					<div class="bg-base-200 flex flex-wrap items-center gap-2 p-2 text-sm">
						<span>„{p.name}“ zusammenführen in</span>
						<select class="select select-bordered select-sm flex-1" bind:value={mergeIntoId} aria-label="Zielperson">
							{#each mergeCandidates as c (c.id)}
								<option value={c.id}>{c.name}{c.email ? ` · ${c.email}` : ''}</option>
							{/each}
						</select>
						<button class="btn btn-primary btn-xs" onclick={confirmMerge} disabled={mergeIntoId == null}>Zusammenführen</button>
						<button class="btn btn-ghost btn-xs" onclick={() => (mergingId = null)} aria-label="Abbrechen">
							<i class="fa-solid fa-xmark"></i>
						</button>
						{#if mergeError}<p class="text-error w-full text-xs">{mergeError}</p>{/if}
					</div>
				{/if}
			{:else}
				<p class="text-sm text-base-content/60">
					{conferenceId ? 'Noch keine Personen angelegt.' : 'Erst eine Konferenz auswählen.'}
				</p>
			{/each}
		</div>

		{#if canEdit}
		<div class="flex gap-2">
			<input class="input input-bordered input-sm flex-1" placeholder="Name" bind:value={newName} disabled={!conferenceId} />
			<input
				class="input input-bordered input-sm flex-1 {newEmailValid ? '' : 'input-error'}"
				placeholder="E-Mail (optional)"
				value={newEmail}
				oninput={(e) => {
					emailTouched = true;
					newEmail = (e.target as HTMLInputElement).value;
				}}
				disabled={!conferenceId}
			/>
			<button
				class="btn btn-primary btn-sm"
				onclick={addPerson}
				disabled={saving || !newName.trim() || !conferenceId || !newEmailValid}
				aria-label="Person hinzufügen"
			>
				<i class="fa-solid fa-plus"></i>
			</button>
		</div>
		{#if !newEmailValid}
			<p class="text-xs text-error">Das sieht nicht nach einer gültigen E-Mail-Adresse aus.</p>
		{/if}
		<p class="text-xs text-base-content/60">
			Ohne E-Mail sieht die Person beim Login keinen Zeitplan – nur eine hier hinterlegte Adresse zählt
			(Vorschlag nach dem Schema <code>v.nachname@dmun.de</code>).
		</p>
		{/if}
	</div>
</div>
