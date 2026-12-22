<!-- Zeigt die offene Rückfrage aus #lib/utils/dialogs. Enter bestätigt, Esc oder ein Klick daneben bricht ab. -->
<script lang="ts">
	import { dialogs } from '#lib/utils/dialogs.svelte.ts';

	const request = $derived(dialogs.current);
	const id = $props.id();
	// showModal() hält den Fokus im Dialog und gibt ihn beim Schließen zurück.
	function modal(node: HTMLDialogElement) {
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
						autofocus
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
