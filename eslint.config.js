import js from '@eslint/js';
import prettier from 'eslint-config-prettier';
import svelte from 'eslint-plugin-svelte';
import globals from 'globals';
import ts from 'typescript-eslint';

export default ts.config(
	js.configs.recommended,
	...ts.configs.recommended,
	...svelte.configs.recommended,
	prettier,
	...svelte.configs.prettier,
	{ languageOptions: { globals: { ...globals.browser, ...globals.node } } },
	{
		files: ['**/*.svelte', '**/*.svelte.ts'],
		languageOptions: { parserOptions: { parser: ts.parser } }
	},
	{
		rules: {
			'@typescript-eslint/no-unused-vars': [
				'error',
				{ argsIgnorePattern: '^_', varsIgnorePattern: '^_' }
			],
			// Lokale Map/Set/Date in Funktionen und $derived sollen nicht reaktiv sein.
			'svelte/prefer-svelte-reactivity': 'off',
			// Die App läuft ohne paths.base, resolve() brächte nichts.
			'svelte/no-navigation-without-resolve': 'off',
			// {' '} und {', '} steuern Leerraum zwischen Inline-Elementen bewusst.
			'svelte/no-useless-mustaches': 'off'
		}
	},
	{
		// `workspace;` in $effect liest bewusst nur, damit der Effekt davon abhängt.
		files: ['**/*.svelte', '**/*.svelte.ts'],
		rules: { '@typescript-eslint/no-unused-expressions': 'off' }
	},
	{ files: ['scripts/**'], rules: { '@typescript-eslint/no-explicit-any': 'off' } },
	{ ignores: ['build/', '.svelte-kit/', 'drizzle/', 'src/lib/api/rumbleClient/', 'dev/', 'shots/'] }
);
