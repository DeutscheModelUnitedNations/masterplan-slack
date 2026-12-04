<!--
	Rollen bündeln Berechtigungen; Zuweisungen geben eine Rolle per E-Mail für alle Veranstaltungen
	oder einen Jahrgang (Projekt + Jahr, also alle Veranstaltungen darin). Rollen selbst ändern nur, wer
	roles.manage für alle hat; Zuweisungen auch, wer es nur für einen Jahrgang hat. Der Server lässt nur Rechte weitergeben, die man selbst hat.
-->
<script lang="ts">
	import { PERMISSION_GROUPS, can, type Access, type Permission, type Role, type RoleAssignment } from '$lib/permissions';
	import { editionLabel, type Event } from '$lib/types';
	import { client } from '$lib/api/rumbleClient/client';
	import { errorMessage } from '$lib/api/call';

	let { access, events }: { access: Access; events: Event[] } = $props();

	let roles = $state<Role[]>([]);
	let assignments = $state<RoleAssignment[]>([]);
	let globalAdmins = $state<string[]>([]);
	let error = $state('');

	const editRoles = $derived(can(access, 'roles.manage'));
	// Geltungsbereiche, in denen zugewiesen werden darf: '' = alle Veranstaltungen, sonst ein Jahrgang.
	const editions = $derived([
		...new Map(events.map((e) => [e.editionId, { id: String(e.editionId), name: editionLabel(e), eventId: e.id }])).values()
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

	// Änderung ausführen, Fehlermeldung des Servers oben zeigen, danach neu laden.
	async function call(work: () => Promise<unknown>) {
		error = '';
		try {
			await work();
		} catch (e) {
			error = errorMessage(e);
		}
		await load();
	}

	function togglePermission(role: Role, perm: Permission, on: boolean) {
		role.permissions = on ? [...role.permissions, perm] : role.permissions.filter((p) => p !== perm);
	}

	let newRoleName = $state('');
	async function addRole() {
		await call(() => client.mutate.createRole({ __args: { name: newRoleName, permissions: [] }, id: true }));
		newRoleName = '';
	}

	let newEmail = $state('');
	let newRoleId = $state<number | null>(null);
	let newScope = $state('');
	$effect(() => {
		if (!scopes.some((s) => s.id === newScope)) newScope = scopes[0]?.id ?? '';
	});
	async function addAssignment() {
		const roleId = newRoleId;
		if (roleId == null) return;
		await call(() =>
			client.mutate.createRoleAssignment({ __args: { email: newEmail, roleId, editionId: newScope ? Number(newScope) : null }, id: true })
		);
		if (!error) newEmail = '';
	}

	const roleName = (id: number) => roles.find((r) => r.id === id)?.name ?? '?';
	const scopeName = (editionId: number | null) =>
		editionId == null ? 'Alle Veranstaltungen' : (editions.find((p) => p.id === String(editionId))?.name ?? `Jahrgang ${editionId}`);
</script>

<div class="flex flex-col gap-8">
	{#if error}
		<div class="alert alert-error" role="alert">{error}</div>
	{/if}

	<section class="flex flex-col gap-3">
		<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">Global Admins</h2>
		<p class="text-sm text-base-content/60">
			Haben immer alle Berechtigungen. Festgelegt über die Umgebungsvariable <code>ADMIN_EMAILS</code>, nicht hier änderbar.
		</p>
		<ul class="flex flex-wrap gap-2">
			{#each globalAdmins as email (email)}
				<li class="badge badge-outline">{email}</li>
			{:else}
				<li class="text-sm text-base-content/60">Keine eingetragen.</li>
			{/each}
		</ul>
	</section>

	<section class="flex flex-col gap-3">
		<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">Zuweisungen</h2>
		<div class="overflow-x-auto">
			<table class="table table-sm">
				<thead>
					<tr><th>E-Mail</th><th>Rolle</th><th>Gilt für</th><th></th></tr>
				</thead>
				<tbody>
					{#each assignments as a (a.id)}
						<tr>
							<td>{a.email}</td>
							<td>{roleName(a.roleId)}</td>
							<td>{scopeName(a.editionId)}</td>
							<td class="text-right">
								<button
									class="btn btn-ghost btn-xs text-error"
									aria-label="Zuweisung entfernen"
									onclick={() => call(() => client.mutate.deleteRoleAssignment({ __args: { id: a.id } }))}
								>
									<i class="fa-solid fa-trash"></i>
								</button>
							</td>
						</tr>
					{:else}
						<tr><td colspan="4" class="text-base-content/60">Noch keine Zuweisungen.</td></tr>
					{/each}
				</tbody>
			</table>
		</div>
		<form
			class="grid gap-2 sm:grid-cols-[2fr_1fr_1fr_auto]"
			onsubmit={(e) => {
				e.preventDefault();
				addAssignment();
			}}
		>
			<input class="input input-bordered input-sm" type="email" placeholder="v.nachname@dmun.de" bind:value={newEmail} required />
			<select class="select select-bordered select-sm" bind:value={newRoleId} required aria-label="Rolle">
				<option value={null} disabled>Rolle wählen</option>
				{#each roles as r (r.id)}
					<option value={r.id}>{r.name}</option>
				{/each}
			</select>
			<select class="select select-bordered select-sm" bind:value={newScope} aria-label="Gilt für">
				{#each scopes as s (s.id)}
					<option value={s.id}>{s.name}</option>
				{/each}
			</select>
			<button class="btn btn-primary btn-sm" disabled={!newEmail || newRoleId == null} aria-label="Zuweisung hinzufügen">
				<i class="fa-solid fa-plus"></i>
			</button>
		</form>
	</section>

	<section class="flex flex-col gap-3">
		<h2 class="text-primary border-base-300 border-b pb-3 text-xl leading-none font-light">Rollen</h2>
		{#if !editRoles}
			<p class="text-sm text-base-content/60">Rollen ändern kann nur, wer Rollen für alle Veranstaltungen verwalten darf.</p>
		{/if}
		{#each roles as role (role.id)}
			<div class="bg-base-200 flex flex-col gap-3 p-4">
				<div class="flex items-center gap-2">
					<input class="input input-bordered input-sm flex-1 font-bold" bind:value={role.name} disabled={!editRoles} aria-label="Rollenname" />
					{#if editRoles}
						<button class="btn btn-primary btn-sm" onclick={() => call(() => client.mutate.updateRole({ __args: { id: role.id, name: role.name, permissions: role.permissions } }))}>Speichern</button>
						<button
							class="btn btn-ghost btn-sm text-error"
							aria-label="Rolle löschen"
							onclick={() => confirm(`Rolle „${role.name}“ und alle ihre Zuweisungen löschen?`) && call(() => client.mutate.deleteRole({ __args: { id: role.id } }))}
						>
							<i class="fa-solid fa-trash"></i>
						</button>
					{/if}
				</div>
				<div class="grid gap-x-6 gap-y-2 sm:grid-cols-2 lg:grid-cols-4">
					{#each PERMISSION_GROUPS as group (group.label)}
						<fieldset class="flex flex-col gap-1">
							<legend class="text-xs font-bold uppercase opacity-70">{group.label}</legend>
							{#each group.permissions as perm (perm.id)}
								<label class="flex cursor-pointer items-center gap-2 text-sm">
									<input
										type="checkbox"
										class="checkbox checkbox-xs"
										checked={role.permissions.includes(perm.id)}
										disabled={!editRoles}
										onchange={(e) => togglePermission(role, perm.id, e.currentTarget.checked)}
									/>
									{perm.label}
								</label>
							{/each}
						</fieldset>
					{/each}
				</div>
			</div>
		{/each}
		{#if editRoles}
			<form
				class="flex gap-2"
				onsubmit={(e) => {
					e.preventDefault();
					addRole();
				}}
			>
				<input class="input input-bordered input-sm flex-1" placeholder="Neue Rolle, z.B. Logistik" bind:value={newRoleName} required />
				<button class="btn btn-primary btn-sm" disabled={!newRoleName.trim()} aria-label="Rolle hinzufügen">
					<i class="fa-solid fa-plus"></i>
				</button>
			</form>
		{/if}
	</section>
</div>
