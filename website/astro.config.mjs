// @ts-check
import starlight from '@astrojs/starlight';
import { defineConfig } from 'astro/config';
import starlightLinksValidator from 'starlight-links-validator';
import { remarkVersion } from './scripts/remark-version.mjs';
import { currentVersion } from './scripts/version.mjs';
import { codeTheme, raiseSyntax } from './src/styles/code-theme.mjs';

const version = currentVersion();

export default defineConfig({
	site: 'https://rcardin.github.io',
	base: '/raise4s',
	markdown: { remarkPlugins: [[remarkVersion, { version }]] },
	// The landing page is a component, and remark does not read it.
	vite: { define: { 'import.meta.env.RAISE4S_VERSION': JSON.stringify(version) } },
	integrations: [
		starlight({
			title: 'raise4s',
			description: 'Typed errors for Scala 3, with no wrappers.',
			social: [{ icon: 'github', label: 'GitHub', href: 'https://github.com/rcardin/raise4s' }],
			editLink: { baseUrl: 'https://github.com/rcardin/raise4s/edit/main/website/' },
			customCss: [
				'@fontsource-variable/fredoka',
				'@fontsource-variable/nunito',
				'@fontsource-variable/jetbrains-mono',
				'./src/styles/custom.css',
			],
			components: {
				Header: './src/components/Header.astro',
				PageTitle: './src/components/PageTitle.astro',
				SiteTitle: './src/components/SiteTitle.astro',
				ThemeSelect: './src/components/ThemeSelect.astro',
			},
			expressiveCode: {
				// One theme, because the code blocks are dark in the light theme too.
				themes: [codeTheme],
				shiki: { langs: [raiseSyntax], langAlias: { sbt: 'scala' } },
				// The colours of the design have a good contrast. Do not let the plugin change them.
				minSyntaxHighlightingColorContrast: 0,
				defaultProps: { frame: 'none' },
				styleOverrides: {
					borderColor: '#1d1b3a',
					borderRadius: '18px',
					borderWidth: '2px',
					codeFontFamily: 'var(--sl-font-mono)',
					codeFontSize: '0.9375rem',
					codeLineHeight: '1.7',
					codePaddingBlock: '1.35rem',
					codePaddingInline: '1.5rem',
					frames: { frameBoxShadowCssValue: 'none' },
				},
			},
			plugins: [
				// The Scaladoc is not a page of Starlight. `npm run check` follows the links to it.
				starlightLinksValidator({ exclude: ['/raise4s/api/**'] }),
			],
			sidebar: [
				{ label: 'Tutorials', items: ['tutorials/getting-started'] },
				{
					label: 'How-to guides',
					items: [
						'how-to/handle-exceptions',
						'how-to/recover-from-errors',
						'how-to/react-to-errors',
						'how-to/check-conditions',
						'how-to/accumulate-errors',
						'how-to/convert-to-wrapped-types',
						'how-to/trace-errors',
						'how-to/use-with-cats',
						'how-to/test-with-munit',
						'how-to/test-with-scalatest',
						'how-to/migrate-from-0.5.0',
					],
				},
				{ label: 'Explanation', items: ['explanation/the-raise-dsl', 'explanation/strategies'] },
				{
					label: 'Reference',
					items: ['reference/modules', { label: 'API', link: '/api/', attrs: { class: 'leaves-site' } }],
				},
			],
		}),
	],
});
