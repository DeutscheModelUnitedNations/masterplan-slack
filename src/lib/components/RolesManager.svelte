<!--
	Rollen bündeln Berechtigungen; Zuweisungen geben eine Rolle per E-Mail für alle Veranstaltungen
	oder einen Jahrgang (Projekt + Jahr, also alle Veranstaltungen darin). Rollen selbst ändern nur, wer
	roles.manage für alle hat; Zuweisungen auch, wer es nur für einen Jahrgang hat. Der Server lässt nur Rechte weitergeben, die man selbst hat.
-->
<script lang="ts">
	import {
		IMPLIED_BY,
		PERMISSION_GROUPS,
		can,
		type Access,
		type Permission,
		type Role,
		type RoleAssignment
	} from '#lib/permissions.ts';
	import { editionLabel, type Event } from '#lib/types.ts';
	import { client } from '#lib/api/rumbleClient/client.ts';
	import { fetchGroups, fetchPeople } from '#lib/api/places.ts';
	import { toast } from 'svelte-sonner';
	import { change } from '#lib/api/raw.ts';
	import type { Group, Person } from '#lib/types.ts';
	import PeoplePicker from './PeoplePicker.svelte';
	import { errorMessage } from '#lib/api/call.ts';
	import { confirmDialog } from '#lib/utils/dialogs.svelte.ts';
	import { leavePanel } from '#lib/utils/panel.ts';
	import { navigate, useOpen } from '#lib/utils/url.svelte.ts';
	import PageHead from './PageHead.svelte';
	import SidePanel from './SidePanel.svelte';

	let { access, events }: { access: Access; events: Event[] } = $props();

	let roles = $state<Role[]>([]);
	let assignments = $state<RoleAssignment[]>([]);
	let globalAdmins = $state<string[]>([]);
	let error = $state('');
	let saving = $state(false);

	const editRoles = $derived(can(access, 'roles.manage'));
	// Geltungsbereiche, in denen zugewiesen werden darf: '' = alle Veranstaltungen, sonst ein Jahrgang.
	const editions = $derived([
		...new Map(
			events.map((e) => [
				e.editionId,
				{ id: String(e.editionId), name: editionLabel(e), eventId: e.id }
			])
		).values()
	]);
	const scopes = $derived([
		...(editRoles ? [{ id: '', name: 'Alle Veranstaltungen' }] : []),
		...editions.filter((p) => can(access, 'roles.manage', p.eventId))
	]);

	async function load() {
		const [r, a, g] = await Promise.all([
			client.query.roles({ id: true, name: true, permissions: true }),
			client.query.roleAssignments({ id: true, email: true, roleId: true, editionId: true }),
			client.query.globalAdmins()
		]).catch(() => [[], [], []] as const);
		roles = r.map((x) => ({ ...x, permissions: [...x.permissions] })) as Role[];
		assignments = a.map((x) => ({ ...x }));
		globalAdmins = [...(g as unknown as string[])];
	}
	$effect(() => {
		load();
	});

	// Änderung ausführen, Fehlermeldung des Servers im Panel bzw. oben zeigen, danach neu laden.
	async function call(work: () => Promise<unknown>): Promise<boolean> {
		error = '';
		saving = true;
		try {
			await work();
		} catch (e) {
			error = errorMessage(e);
		}
		await load();
		saving = false;
		return !error;
	}

	// ---- Seitenpanel: Rolle (id null = neu) oder neue Zuweisung ----------------------
	type Form =
		| { type: 'role'; id: number | null; name: string; permissions: Permission[] }
		| { type: 'assign'; emails: string; personIds: number[]; roleId: number | null; scope: string };
	let form = $state<Form | null>(null);
	let clean = '';
	const dirty = $derived(form != null && !saving && JSON.stringify(form) !== clean);

	async function open(next: Form) {
		if (!(await leavePanel())) return;
		form = next;
		clean = JSON.stringify(next);
		navigate({ offen: next.type === 'role' ? next.id : null });
		error = '';
	}
	const openRole = (role: Role | null) =>
		open({
			type: 'role',
			id: role?.id ?? null,
			name: role?.name ?? '',
			permissions: [...(role?.permissions ?? [])]
		});
	const openAssign = () =>
		open({ type: 'assign', emails: '', personIds: [], roleId: null, scope: scopes[0]?.id ?? '' });

	// Personen des gewählten Jahrgangs mit E-Mail zum Anhaken; ohne „Personen ansehen“ bleibt die Liste leer.
	let pickable = $state<Person[]>([]);
	let pickGroups = $state<Group[]>([]);
	const assignScope = $derived(form?.type === 'assign' ? form.scope : null);
	$effect(() => {
		const eventId = editions.find((e) => e.id === assignScope)?.eventId;
		pickable = [];
		pickGroups = [];
		if (eventId == null) return;
		let stale = false;
		Promise.all([fetchPeople(eventId), fetchGroups(eventId)])
			.then(([p, g]) => {
				if (stale) return;
				pickable = p.filter((x) => x.email);
				pickGroups = g;
			})
			.catch(() => {});
		return () => {
			stale = true;
		};
	});
	// Eingefügte Liste, getrennt durch Komma, Semikolon oder Zeilen. Aus dem Mailprogramm kopiert
	// („Max Muster <max@dmun.de>“) zählt nur die Adresse; ohne @ bleibt der Text, damit der Server ihn nennt.
	const typed = (text: string) =>
		text.split(/[,;\n]+/).flatMap((entry) => {
			const angle = entry.match(/<([^>]*)>/)?.[1];
			if (angle != null) return angle.trim() ? [angle.trim()] : [];
			const words = entry
				.split(/\s+/)
				.map((t) => t.replace(/^["']+|["']+$/g, ''))
				.filter(Boolean);
			const mails = words.filter((t) => t.includes('@'));
			return mails.length ? mails : words;
		});
	const chosenEmails = $derived(
		form?.type === 'assign'
			? [
					...new Set(
						[
							...pickable
								.filter((p) => form?.type === 'assign' && form.personIds.includes(p.id))
								.map((p) => p.email!),
							...typed(form.emails)
						].map((e) => e.toLowerCase())
					)
				]
			: []
	);
	const hasRole = (email: string | null) => {
		const f = form;
		return (
			f?.type === 'assign' &&
			assignments.some(
				(a) =>
					a.email === email?.toLowerCase() &&
					a.roleId === f.roleId &&
					String(a.editionId ?? '') === f.scope
			)
		);
	};

	function close() {
		form = null;
		navigate({ offen: null });
	}
	useOpen(
		() => (editRoles ? roles : []),
		() => (form?.type === 'role' ? form.id : null),
		openRole
	);

	async function saveRole() {
		if (form?.type !== 'role') return;
		const mine = form;
		const { id, name, permissions } = form;
		const ok = await call(async () => {
			if (id == null) await client.mutate.createRole({ __args: { name, permissions }, id: true });
			else await client.mutate.updateRole({ __args: { id, name, permissions } });
		});
		if (ok && form === mine) close();
	}
	async function removeRole(id: number, name: string) {
		if (
			!(await confirmDialog({
				title: `Rolle „${name}“ und alle ihre Zuweisungen löschen?`,
				text: 'Das lässt sich nicht rückgängig machen.',
				confirmLabel: 'Löschen',
				danger: true
			}))
		)
			return;
		if (await call(() => client.mutate.deleteRole({ __args: { id } }))) close();
	}
	async function saveAssignment() {
		if (form?.type !== 'assign' || form.roleId == null) return;
		const mine = form;
		const { roleId, scope } = form;
		let result = { added: 0, existing: 0 };
		if (
			await call(async () => {
				result = await change<typeof result>('createRoleAssignments', {
					emails: chosenEmails,
					roleId,
					editionId: scope ? Number(scope) : null
				});
			})
		) {
			toast.success(
				[
					`„${roleName(roleId)}“ ${result.added} ${result.added === 1 ? 'Person' : 'Personen'} zugewiesen`,
					result.existing && `${result.existing} hatten sie schon`
				]
					.filter(Boolean)
					.join(', ') + '.'
			);
			if (form === mine) close();
		}
	}
	async function removeAssignment(a: RoleAssignment) {
		if (
			await confirmDialog({
				title: `Rolle „${roleName(a.roleId)}“ entziehen?`,
				text: `${a.email} verliert sie für: ${scopeName(a.editionId)}.`,
				confirmLabel: 'Entziehen',
				danger: true
			})
		)
			call(() => client.mutate.deleteRoleAssignment({ __args: { id: a.id } }));
	}

	const roleName = (id: number) => roles.find((r) => r.id === id)?.name ?? '?';
	const scopeName = (editionId: number | null) =>
		editionId == null
			? 'Alle Veranstaltungen'
			: (editions.find((p) => p.id === String(editionId))?.name ?? `Jahrgang ${editionId}`);
	// „Ablaufplan bearbeiten, Personen ansehen“ - ohne das, was ein anderes Recht schon einschließt (ansehen in bearbeiten).
	const summary = (perms: Permission[]) =>
		PERMISSION_GROUPS.flatMap((g) => {
			const on = g.permissions.filter((p) => perms.includes(p.id));
			if (!on.length) return [];
			const shown = on.filter((p) => !on.some((o) => o.id === IMPLIED_BY[p.id]));
			return [`${g.label}: ${shown.map((p) => p.label).join(' und ')}`];
		});
</script>

<PageHead
	help="rollen"
	title="Rollen"
	text="Eine Rolle bündelt Berechtigungen. Zugewiesen wird sie per E-Mail, für alle Veranstaltungen oder einen Jahrgang."
>
	{#if scopes.length}
		<button class="btn btn-primary btn-sm" onclick={openAssign}>
			<i class="ph-bold ph-plus" aria-hidden="true"></i> Rolle zuweisen
		</button>
	{/if}
</PageHead>

<div class="flex flex-col gap-10">
	{#if error && !form}
		<p class="bg-error/15 px-4 py-3 text-sm" role="alert">{error}</p>
	{/if}

	<section class="flex flex-col" data-tour="zuweisungen">
		<h2 class="section-title">Wer darf was</h2>
		<ul>
			{#each globalAdmins as email (email)}
				<li
					class="border-base-300/70 grid min-h-11 items-center gap-x-6 border-b py-1.5 sm:grid-cols-[minmax(0,2fr)_minmax(0,1fr)_minmax(0,1fr)_6rem]"
				>
					<span class="truncate font-medium">{email}</span>
					<span>Global Admin</span>
					<span
						class="text-base-content/70 text-sm sm:col-span-2"
						title="Steht in der Umgebungsvariable ADMIN_EMAILS"
					>
						Alles, fest in der Server-Konfiguration
					</span>
				</li>
			{/each}
			{#each assignments as a (a.id)}
				<li
					class="border-base-300/70 grid min-h-11 items-center gap-x-6 border-b py-1.5 sm:grid-cols-[minmax(0,2fr)_minmax(0,1fr)_minmax(0,1fr)_6rem]"
				>
					<span class="truncate font-medium">{a.email}</span>
					<span class="truncate">{roleName(a.roleId)}</span>
					<span class="text-base-content/70 truncate text-sm">{scopeName(a.editionId)}</span>
					<button
						class="btn btn-ghost btn-xs text-danger justify-self-start sm:justify-self-end"
						onclick={() => removeAssignment(a)}
						aria-label="{a.email} die Rolle entziehen"
					>
						Entziehen
					</button>
				</li>
			{/each}
		</ul>
		{#if !assignments.length}
			<p class="text-base-content/70 py-4 text-sm">
				Noch niemandem ist eine Rolle zugewiesen. Ohne Rolle sieht man nur „Mein Plan“ und „Meine
				Getränke“.
			</p>
		{/if}
	</section>

	<section class="flex flex-col" data-tour="rollen">
		<div class="border-base-300 flex items-center justify-between gap-4 border-b pb-3">
			<h2 class="text-xl leading-none font-light">Rollen</h2>
			{#if editRoles}<button class="btn btn-outline btn-sm" onclick={() => openRole(null)}>
					<i class="ph-bold ph-plus" aria-hidden="true"></i> Neue Rolle
				</button>{/if}
		</div>
		<ul>
			{#each roles as role (role.id)}
				{@const on = form?.type === 'role' && form.id === role.id}
				{@const n = assignments.filter((a) => a.roleId === role.id).length}
				<li class="border-base-300/70 border-b">
					<button
						type="button"
						class="hover:bg-base-200 relative grid w-full cursor-pointer gap-x-6 py-3 pr-3 pl-5 text-left sm:grid-cols-[minmax(0,1fr)_minmax(0,3fr)_auto] {on
							? 'bg-base-200'
							: ''}"
						onclick={() => openRole(role)}
					>
						{#if on}<span
								aria-hidden="true"
								class="bg-accent absolute inset-y-2 left-1 w-1.5 rounded-full"
							></span>{/if}
						<span class="font-medium">{role.name}</span>
						<span class="text-base-content/75 text-sm leading-6">
							{summary(role.permissions).join('; ') || 'Noch keine Berechtigungen'}
						</span>
						<span class="text-base-content/70 text-sm leading-6">
							{n === 1 ? '1 Zuweisung' : `${n} Zuweisungen`}
						</span>
					</button>
				</li>
			{/each}
		</ul>
	</section>
</div>

{#if form}
	{#key form.type === 'role' ? form.id : 'assign'}
		<SidePanel
			title={form.type === 'assign'
				? 'Rolle zuweisen'
				: form.id == null
					? 'Neue Rolle'
					: form.name || 'Rolle'}
			{dirty}
			onClose={close}
		>
			{#if error}<p class="bg-error/15 px-4 py-3 text-sm" role="alert">{error}</p>{/if}
			{#if form.type === 'assign'}
				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">Rolle</span>
					<select class="select w-full" bind:value={form.roleId} data-autofocus>
						<option value={null} disabled>Rolle wählen</option>
						{#each roles as r (r.id)}<option value={r.id}>{r.name}</option>{/each}
					</select>
				</label>
				{#if form.roleId != null}
					<ul class="bg-base-200 px-4 py-3 text-sm">
						{#each summary(roles.find((r) => form?.type === 'assign' && r.id === form.roleId)?.permissions ?? []) as line (line)}<li>
								{line}
							</li>{:else}<li>Diese Rolle hat noch keine Berechtigungen.</li>{/each}
					</ul>
				{/if}
				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">Gilt für</span>
					<select class="select w-full" bind:value={form.scope}>
						{#each scopes as s (s.id)}<option value={s.id}>{s.name}</option>{/each}
					</select>
				</label>
				{#if pickable.length}
					{@const f = form}
					<div class="border-base-300 border-t pt-4">
						<PeoplePicker
							people={pickable}
							groups={pickGroups}
							selected={new Set(f.personIds)}
							onToggle={(id) =>
								(f.personIds = f.personIds.includes(id)
									? f.personIds.filter((x) => x !== id)
									: [...f.personIds, id])}
							onSet={(ids, on) =>
								(f.personIds = on
									? [...new Set([...f.personIds, ...ids])]
									: f.personIds.filter((x) => !ids.includes(x)))}
						>
							{#snippet extra(p)}
								{#if hasRole(p.email)}<span class="text-base-content/70 text-xs">
										hat sie schon
									</span>{/if}
							{/snippet}
						</PeoplePicker>
					</div>
				{/if}
				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">
						{#if pickable.length}Weitere E-Mails
							<span class="text-base-content/70 font-normal">(optional)</span>{:else}E-Mails{/if}
					</span>
					<textarea
						class="textarea w-full"
						rows="3"
						placeholder="v.nachname@dmun.de, b.beispiel@dmun.de"
						bind:value={form.emails}></textarea>
					<span class="text-base-content/70 text-sm">
						Die Adressen, mit denen sich die Personen hier anmelden. Getrennt durch Komma, Semikolon
						oder Zeilenumbruch.
					</span>
				</label>
			{:else}
				{#if !editRoles}<p class="text-base-content/70 text-sm">
						Rollen ändern kann nur, wer Rollen für alle Veranstaltungen verwalten darf.
					</p>{/if}
				<label class="flex flex-col gap-1">
					<span class="text-sm font-bold">Name</span>
					<input
						class="input w-full"
						placeholder="z. B. Logistik"
						bind:value={form.name}
						disabled={!editRoles}
						data-autofocus={form.id == null ? true : undefined}
					/>
				</label>
				{#each PERMISSION_GROUPS as group (group.label)}
					<fieldset class="border-base-300 grid grid-cols-[8rem_1fr] border-t pt-3">
						<legend class="sr-only">{group.label}</legend>
						<span class="text-sm leading-9 font-bold" aria-hidden="true">{group.label}</span>
						<div>
							{#each group.permissions as perm (perm.id)}
								<label class="flex min-h-9 cursor-pointer items-center gap-2 text-sm">
									<input
										type="checkbox"
										class="checkbox checkbox-sm checkbox-primary"
										value={perm.id}
										bind:group={form.permissions}
										disabled={!editRoles}
									/>
									{perm.label}
								</label>
							{/each}
						</div>
					</fieldset>
				{/each}
			{/if}
			{#snippet footer()}
				{#if form?.type === 'assign'}
					<button
						class="btn btn-primary ml-auto"
						onclick={saveAssignment}
						disabled={saving || !chosenEmails.length || form.roleId == null}
					>
						{chosenEmails.length > 1 ? `${chosenEmails.length} Personen zuweisen` : 'Zuweisen'}
					</button>
				{:else if form?.type === 'role' && editRoles}
					{@const { id, name } = form}
					{#if id != null}<button
							class="btn btn-ghost btn-sm text-danger"
							onclick={() => removeRole(id, name)}
							disabled={saving}
						>
							Löschen
						</button>{/if}
					<button
						class="btn btn-primary ml-auto"
						onclick={saveRole}
						disabled={saving || !name.trim()}
					>
						{id == null ? 'Anlegen' : 'Speichern'}
					</button>
				{/if}
			{/snippet}
		</SidePanel>
	{/key}
{/if}
