<!-- Spaltenkopf zum Sortieren: ein Klick aufsteigend, noch einer absteigend. -->
<script lang="ts">
	import { nextSort, type Sort } from '#lib/sort.ts';

	let {
		label,
		by,
		sort = $bindable(),
		class: cls = ''
	}: { label: string; by: string; sort: Sort; class?: string } = $props();
	const on = $derived(sort.by === by);
</script>

<th class="font-normal {cls}" aria-sort={on ? (sort.desc ? 'descending' : 'ascending') : undefined}>
	<button
		type="button"
		class="hover:text-base-content inline-flex max-w-full cursor-pointer items-center gap-1 pointer-coarse:min-h-10 {on
			? 'text-base-content font-bold'
			: ''}"
		onclick={() => (sort = nextSort(sort, by))}
	>
		<span class="truncate">{label}</span>
		<i
			class="ph-bold {on
				? sort.desc
					? 'ph-caret-down'
					: 'ph-caret-up'
				: 'ph-caret-up-down'} text-xs"
			aria-hidden="true"
		></i>
	</button>
</th>
