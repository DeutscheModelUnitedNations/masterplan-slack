<!-- Auswahl unter wenigen Möglichkeiten, alle sichtbar (statt Schalter oder Aufklappliste). -->
<script lang="ts" generics="T extends string">
	let {
		value = $bindable(),
		options,
		label,
		disabled = false,
		onchange
	}: {
		value: T;
		options: { id: T; label: string; icon?: string; disabled?: boolean }[];
		label: string;
		disabled?: boolean;
		onchange?: (value: T) => void;
	} = $props();
</script>

<div
	class="bg-base-200 inline-flex max-w-full shrink-0 gap-0.5 overflow-x-auto p-0.5"
	role="group"
	aria-label={label}
	data-tour={label === 'Ansicht' ? 'ansicht' : undefined}
>
	{#each options as o (o.id)}
		<button
			type="button"
			class="min-h-8 shrink-0 cursor-pointer px-3 text-sm whitespace-nowrap disabled:cursor-not-allowed disabled:opacity-45 {value ===
			o.id
				? 'bg-base-100 ring-base-content/40 font-bold ring-1 ring-inset'
				: 'hover:bg-base-300/60'}"
			aria-pressed={value === o.id}
			disabled={disabled || o.disabled}
			onclick={() => {
				if (value === o.id) return;
				value = o.id;
				onchange?.(o.id);
			}}
		>
			{#if o.icon}<i
					class="{value === o.id ? 'ph-fill' : 'ph-duotone'} {o.icon} mr-1.5"
					aria-hidden="true"
				></i>{/if}{o.label}
		</button>
	{/each}
</div>
