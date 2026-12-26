<!-- Gruppen: benannte Personenmengen, die im Ablaufplan mit einem Klick eingeteilt werden. -->
<script lang="ts">
	import { client } from '#lib/api/rumbleClient/client.ts';
	import { act } from '#lib/api/call.ts';
	import { SCOPES, type Group, type Person, type Scope } from '#lib/types.ts';
	import { confirmDialog } from '#lib/utils/dialogs.svelte.ts';
	import { leavePanel } from '#lib/utils/panel.ts';
	import { navigate, useOpen } from '#lib/utils/url.svelte.ts';
	import MascotNote from './MascotNote.svelte';
	import History from './History.svelte';
	import MoreMenu from './MoreMenu.svelte';
	import PageHead from './PageHead.svelte';
	import PeoplePicker from './PeoplePicker.svelte';
	import SidePanel from './SidePanel.svelte';

	let {
		groups,
		people,
		eventId,
		canEdit,
		reload
	}: {
		groups: Group[];
		people: Person[];
		eventId: number | null;
		canEdit: boolean;
		reload: () => void;
	} = $props();

	const nameOf = $derived(new Map(people.map((p) => [p.id, p.name])));
	const names = (g: Group) =>
		g.personIds
			.map((id) => nameOf.get(id) ?? '?')
			.sort((a, b) => a.localeCompare(b, 'de'))
			.join(', ');
	// Geteilte gehören der Veranstaltung, in der sie angelegt wurden; „nur diese“ hieße dort, nicht hier.
	const scopeLabel = (s: Scope, group?: Group | null) =>
		s === 'event' && group && group.eventId !== eventId
			? 'Nur die Veranstaltung, die sie angelegt hat'
			: (SCOPES.find((x) => x.id === s)?.label ?? s);

	// ---- Seitenpanel: group null = neu ------------------------------------------
	let form = $state<{
		group: Group | null;
		name: string;
		scope: Scope;
		members: Set<number>;
	} | null>(null);
	let saving = $state(false);
	const memberDiff = $derived.by(() => {
		const before = new Set(form?.group?.personIds ?? []);
		const now = form?.members ?? new Set<number>();
		return {
			add: [...now].filter((id) => !before.has(id)),
			remove: [...before].filter((id) => !now.has(id))
		};
	});
	const dirty = $derived(
		form != null &&
			!saving &&
			(form.name !== (form.group?.name ?? '') ||
				form.scope !== (form.group?.scope ?? 'event') ||
				memberDiff.add.length + memberDiff.remove.length > 0)
	);

	async function open(group: Group | null) {
		if (!(await leavePanel())) return;
		form = {
			group,
			name: group?.name ?? '',
			scope: group?.scope ?? 'event',
			members: new Set(group?.personIds ?? [])
		};
		navigate({ offen: group?.id ?? null });
	}
	function close() {
		form = null;
		navigate({ offen: null });
	}
	useOpen(
		() => groups,
		() => form?.group?.id,
		open
	);

	function toggle(id: number) {
		if (!form) return;
		const next = new Set(form.members);
		if (!next.delete(id)) next.add(id);
		form.members = next;
	}

	async function save() {
		if (!form?.name.trim() || !eventId || saving) return;
		const mine = form;
		const { group, scope } = form;
		const name = form.name.trim();
		const { add, remove } = memberDiff;
		const event = eventId;
		saving = true;
		let groupId = group?.id ?? 0;
		const ok = await act(async () => {
			groupId ||= (await client.mutate.createGroup({ __args: { eventId: event, name }, id: true }))
				.id;
			if (group && name !== group.name)
				await client.mutate.renameGroup({ __args: { id: groupId, name } });
			for (const personId of add)
				await client.mutate.setGroupMember({ __args: { groupId, personId, member: true } });
			for (const personId of remove)
				await client.mutate.setGroupMember({ __args: { groupId, personId, member: false } });
			if (scope !== (group?.scope ?? 'event'))
				await client.mutate.setGroupScope({ __args: { id: groupId, scope } });
		});
		// Beim Anlegen kann die Gruppe trotz Fehler schon da sein; offen lassen hieße doppelt anlegen. Gibt es
		// sie nicht (z. B. Name vergeben), bleibt alles stehen, auch die Häkchen.
		if ((ok || (!group && groupId)) && form === mine) close();
		saving = false;
		reload();
	}

	async function remove(group: Group) {
		if (
			!(await confirmDialog({
				title: `Gruppe „${group.name}“ löschen?`,
				text: 'Die Personen und ihre Einteilungen bleiben. 30 Tage lang lässt sich die Gruppe aus dem Papierkorb zurückholen.',
				confirmLabel: 'Löschen',
				danger: true
			}))
		)
			return;
		if (!(await act(() => client.mutate.deleteGroup({ __args: { id: group.id } })))) return;
		close();
		reload();
	}
</script>

<PageHead
	help="gruppen"
	title="Gruppen"
	text="Teams, die du im Ablaufplan mit einem Klick gemeinsam einteilst."
>
	{#if canEdit && eventId}<MoreMenu kind="group" {eventId} onRestored={reload} />{/if}
	{#if canEdit}
		<button class="btn btn-primary btn-sm" onclick={() => open(null)} disabled={!eventId}>
			<i class="ph-bold ph-plus" aria-hidden="true"></i> Gruppe
		</button>
	{/if}
</PageHead>

{#if !eventId}
	<p class="text-base-content/70 text-sm">Wähle zuerst links eine Veranstaltung.</p>
{:else if !groups.length}
	<MascotNote who="agenda" quip="Zwei Personen und ein Klemmbrett sind schon fast ein Gremium.">
		Noch keine Gruppen. {canEdit
			? 'Lege eine an, z. B. für die Generalversammlung, und füge die Personen hinzu.'
			: ''}
	</MascotNote>
{:else}
	<ul class="border-base-300/70 border-t">
		{#each groups as group (group.id)}
			{@const on = form?.group?.id === group.id}
			<li class="border-base-300/70 border-b">
				<button
					type="button"
					class="hover:bg-base-200 relative grid w-full cursor-pointer grid-cols-[1.5rem_minmax(0,1fr)] items-baseline gap-x-3 py-1 text-sm leading-5 pointer-coarse:py-2.5 pr-2 pl-3 text-left sm:grid-cols-[1.5rem_minmax(0,12rem)_minmax(0,1fr)_auto] {on
						? 'bg-base-200'
						: ''}"
					onclick={() => open(group)}
				>
					{#if on}<span
							aria-hidden="true"
							class="bg-accent absolute inset-y-1 left-0.5 w-1.5 rounded-full"
						></span>{/if}
					<span class="text-right font-bold tabular-nums">
						{group.personIds.length}<span class="sr-only">
							{group.personIds.length === 1 ? ' Person' : ' Personen'}
						</span>
					</span>
					<span class="truncate font-medium">{group.name}</span>
					<span class="text-base-content/70 col-start-2 truncate sm:col-start-3">
						{names(group) || 'Noch niemand'}
					</span>
					{#if group.scope !== 'event'}<span
							class="badge badge-ghost badge-sm col-start-2 sm:col-start-4"
						>
							{scopeLabel(group.scope)}
						</span>{/if}
				</button>
			</li>
		{/each}
	</ul>
{/if}

{#if form}
	{#key form.group?.id}
		<SidePanel title={form.group?.name ?? 'Neue Gruppe'} {dirty} onClose={close}>
			<label class="flex flex-col gap-1">
				<span class="text-sm font-bold">Name</span>
				<input
					class="input w-full"
					placeholder="z. B. Chairs"
					bind:value={form.name}
					disabled={!canEdit}
					data-autofocus={form.group ? undefined : true}
				/>
			</label>
			<label class="flex flex-col gap-1">
				<span class="text-sm font-bold">Sichtbar in</span>
				<select class="select w-full" bind:value={form.scope} disabled={!canEdit}>
					{#each SCOPES.filter((s) => s.id !== 'project') as s (s.id)}<option value={s.id}>
							{scopeLabel(s.id, form.group)}
						</option>{/each}
				</select>
			</label>
			<PeoplePicker {people} selected={form.members} onToggle={toggle} disabled={!canEdit} />
			{#if form.group}<History kind="group" id={form.group.id} />{/if}
			{#snippet footer()}
				{#if canEdit}
					{#if form?.group}<button
							class="btn btn-ghost btn-sm text-danger"
							onclick={() => remove(form!.group!)}
						>
							Löschen
						</button>{/if}
					<button
						class="btn btn-primary ml-auto"
						onclick={save}
						disabled={saving || !form?.name.trim()}
					>
						{#if saving}<span class="loading loading-spinner loading-sm"></span>{/if}{form?.group
							? 'Speichern'
							: 'Anlegen'}
					</button>
				{/if}
			{/snippet}
		</SidePanel>
	{/key}
{/if}
