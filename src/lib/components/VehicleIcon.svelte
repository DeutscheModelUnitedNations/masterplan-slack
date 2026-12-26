<!-- Symbol eines Fahrzeugs; der Name steht immer daneben. -->
<script lang="ts">
	import type { Vehicle } from '#lib/types.ts';
	let { vehicle, class: cls = '' }: { vehicle: Pick<Vehicle, 'icon'>; class?: string } = $props();
</script>

<i class="ph-duotone ph-{vehicle.icon} {cls}" aria-hidden="true"></i>
