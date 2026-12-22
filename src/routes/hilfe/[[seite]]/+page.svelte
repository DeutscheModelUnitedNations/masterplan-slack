<!-- Handbuch: links die Seiten, rechts der Text mit Bildern im gewählten Design. -->
<script lang="ts">
	import { theme } from '#lib/utils/theme.svelte.ts';

	let { data } = $props();
</script>

<svelte:head><title>{data.title} – TMK-Bot Handbuch</title></svelte:head>

{#snippet pages()}
	{#each data.nav as group (group.title)}
		<ul class="menu w-full px-0 py-0.5">
			<li class="menu-title">{group.title}</li>
			{#each group.pages as p (p.page)}
				<li>
					<a
						href="/hilfe/{p.page}"
						class={p.page === data.seite ? 'menu-active font-bold' : ''}
						aria-current={p.page === data.seite ? 'page' : undefined}
					>
						{p.title}
					</a>
				</li>
			{/each}
		</ul>
	{/each}
{/snippet}

<div class="mx-auto flex max-w-6xl flex-col gap-6 px-4 py-6 lg:flex-row lg:gap-10 lg:py-10">
	<aside class="flex shrink-0 flex-col gap-2 lg:sticky lg:top-6 lg:h-fit lg:w-60">
		<div class="flex items-center justify-between gap-2">
			<a href="/hilfe" class="text-primary text-xl font-bold">TMK-Bot Handbuch</a>
			<button
				class="btn btn-ghost btn-sm btn-square"
				onclick={() => theme.toggle()}
				aria-label={theme.resolved === 'dark' ? 'Helles Design' : 'Dunkles Design'}
				title={theme.resolved === 'dark' ? 'Helles Design' : 'Dunkles Design'}
			>
				<i class="fa-solid {theme.resolved === 'dark' ? 'fa-sun' : 'fa-moon'}" aria-hidden="true"
				></i>
			</button>
		</div>
		<a href="/" class="link link-hover text-sm opacity-75">
			<i class="fa-solid fa-arrow-left" aria-hidden="true"></i> Zur App
		</a>
		<nav aria-label="Handbuch" class="hidden lg:block">{@render pages()}</nav>
		<details class="lg:hidden">
			<summary class="btn btn-sm w-full">Alle Seiten</summary>
			<nav aria-label="Handbuch">{@render pages()}</nav>
		</details>
	</aside>

	<main class="min-w-0 flex-1">
		<span aria-hidden="true" class="bg-accent mb-3 block h-2 w-16 rounded-full"></span>
		<h1 class="text-primary mb-4 text-3xl leading-tight font-bold">{data.title}</h1>
		{#if data.toc.length > 2}
			<nav aria-label="Auf dieser Seite" class="mb-6 text-sm">
				<span class="font-bold">Auf dieser Seite:</span>
				{#each data.toc as h, i (h.id)}{i ? ' · ' : ' '}<a class="link" href="#{h.id}">
						{h.text}
					</a>{/each}
			</nav>
		{/if}
		<!-- Eigener Text aus docs/handbuch, nicht von Nutzenden -->
		<!-- eslint-disable-next-line svelte/no-at-html-tags -->
		<article class="handbuch max-w-3xl">{@html data.html}</article>
		<nav aria-label="Blättern" class="mt-10 flex max-w-3xl justify-between gap-4 border-t pt-4">
			{#if data.prev}
				<a class="link" href="/hilfe/{data.prev.page}">← {data.prev.title}</a>
			{:else}<span></span>{/if}
			{#if data.next}<a class="link" href="/hilfe/{data.next.page}">{data.next.title} →</a>{/if}
		</nav>
	</main>
</div>

<style>
	.handbuch {
		line-height: 1.7;
	}
	.handbuch :global(h2) {
		margin: 2.25rem 0 0.75rem;
		font-size: 1.5rem;
		font-weight: 700;
		color: var(--color-primary);
		scroll-margin-top: 1rem;
	}
	.handbuch :global(h3) {
		margin: 1.75rem 0 0.5rem;
		font-size: 1.15rem;
		font-weight: 700;
	}
	.handbuch :global(p),
	.handbuch :global(ul),
	.handbuch :global(ol),
	.handbuch :global(table) {
		margin: 0.75rem 0;
	}
	.handbuch :global(ul) {
		list-style: disc;
		padding-left: 1.5rem;
	}
	.handbuch :global(ol) {
		list-style: decimal;
		padding-left: 1.5rem;
	}
	.handbuch :global(li) {
		margin: 0.25rem 0;
	}
	.handbuch :global(a) {
		text-decoration: underline;
	}
	.handbuch :global(code) {
		padding: 0.1rem 0.3rem;
		border-radius: 0.25rem;
		background: var(--color-base-200);
		font-size: 0.9em;
	}
	.handbuch :global(table) {
		border-collapse: collapse;
		width: 100%;
	}
	.handbuch :global(th),
	.handbuch :global(td) {
		border: 1px solid var(--color-base-300);
		padding: 0.4rem 0.6rem;
		text-align: left;
		vertical-align: top;
	}
	/* „> **Tipp:** …“ als Hinweiskasten */
	.handbuch :global(blockquote) {
		margin: 1.25rem 0;
		padding: 0.5rem 1rem;
		border-left: 4px solid var(--color-accent);
		background: var(--color-base-200);
	}
	.handbuch :global(img) {
		margin: 1.25rem 0;
		border: 1px solid var(--color-base-300);
		border-radius: 0.5rem;
		box-shadow: 0 1px 3px rgb(0 0 0 / 0.1);
	}
	:global([data-theme='dark']) .handbuch :global(.shot-light),
	:global(:root:not([data-theme='dark'])) .handbuch :global(.shot-dark) {
		display: none;
	}
</style>
