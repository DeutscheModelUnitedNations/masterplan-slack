<!-- Zeigt die offene Rückfrage aus #lib/utils/dialogs. Enter bestätigt, Esc oder ein Klick daneben bricht ab.
     Mit `mustType` muss man vorher einen Text eingeben oder einfügen. -->
<script lang="ts">
	import { dialogs } from '#lib/utils/dialogs.svelte.ts';

	const request = $derived(dialogs.current);
	const id = $props.id();
	let typed = $state('');
	// Am Knopf statt als toast: der läge hinter dem Dialog
	let copied = $state('');
	const plain = (text: string) => text.replace(/\s+/g, ' ').trim();
	const ready = $derived(!request?.mustType || plain(typed) === plain(request.mustType));
	async function copy(text: string) {
		try {
			await navigator.clipboard.writeText(text);
			copied = 'Kopiert';
		} catch {
			copied = 'Ging nicht, bitte markieren';
		}
	}
	// showModal() hält den Fokus im Dialog und gibt ihn beim Schließen zurück.
	function modal(node: HTMLDialogElement) {
		typed = copied = '';
		node.showModal();
		return () => node.close();
	}
</script>

{#if request}
	{#key request}
		<dialog
			{@attach modal}
			class="modal"
			role="alertdialog"
			aria-labelledby="{id}-title"
			aria-describedby={request.text ? `${id}-text` : undefined}
			oncancel={(e) => {
				e.preventDefault();
				dialogs.answer(false);
			}}
		>
			<div class="modal-box">
				<h2 id="{id}-title" class="text-lg font-bold break-words">{request.title}</h2>
				{#if request.text}<p id="{id}-text" class="pt-2 break-words">{request.text}</p>{/if}
				{#if request.mustType}
					{@const text = request.mustType}
					<div class="flex flex-col gap-2 pt-4">
						<label for="{id}-typed">Gib zum Bestätigen diesen Namen ein:</label>
						<div class="bg-base-200 flex items-center justify-between gap-3 py-1 pr-1 pl-3">
							<strong class="min-w-0 break-words select-all">{text}</strong>
							<button type="button" class="btn btn-ghost btn-sm" onclick={() => copy(text)}>
								<i class="ph-duotone ph-copy" aria-hidden="true"></i>
								<span aria-live="polite">{copied || 'Kopieren'}</span>
							</button>
						</div>
						<!-- svelte-ignore a11y_autofocus -->
						<input
							id="{id}-typed"
							class="input w-full"
							autocomplete="off"
							autocapitalize="off"
							spellcheck="false"
							autofocus
							bind:value={typed}
							onkeydown={(e) => {
								if (e.key === 'Enter' && ready) dialogs.answer(true);
							}}
						/>
					</div>
				{/if}
				<div class="modal-action">
					<button type="button" class="btn btn-ghost" onclick={() => dialogs.answer(false)}>
						{request.cancelLabel ?? 'Abbrechen'}
					</button>
					{#if request.altLabel}<button
							type="button"
							class="btn btn-outline"
							onclick={() => dialogs.answer('alt')}
						>
							{request.altLabel}
						</button>{/if}
					<!-- svelte-ignore a11y_autofocus -->
					<button
						type="button"
						class="btn {request.danger ? 'btn-error' : 'btn-primary'}"
						autofocus={!request.mustType}
						disabled={!ready}
						onclick={() => dialogs.answer(true)}
					>
						{request.confirmLabel}
					</button>
				</div>
			</div>
			<button
				type="button"
				class="modal-backdrop"
				tabindex="-1"
				aria-label="Abbrechen"
				onclick={() => dialogs.answer(false)}
			></button>
		</dialog>
	{/key}
{/if}
