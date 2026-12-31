import { cpSync, existsSync, mkdirSync, readdirSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';

export const API_THEME = '/raise4s/api-theme.css';

export const stylesheetLink = (href) => `<link rel="stylesheet" href="${href}">`;

/**
 * Adds the stylesheet as the last element of the head, because the Scaladoc styles have the same
 * specificity and the last one wins.
 */
export function dress(html, href) {
	const link = stylesheetLink(href);
	return html.includes(link) ? html : html.replace('</head>', `${link}</head>`);
}

/** Replaces `to` with the Scaladoc in `from`, so that no page of an older run stays in the site. */
export function copyApi({ from, to }) {
	if (!existsSync(from)) {
		throw new Error(`no API docs at ${from}: run \`sbt unidoc\` at the repository root`);
	}
	rmSync(to, { recursive: true, force: true });
	cpSync(from, to, { recursive: true });
	for (const entry of readdirSync(to, { recursive: true, withFileTypes: true })) {
		if (!entry.isFile() || !entry.name.endsWith('.html')) continue;
		const file = join(entry.parentPath, entry.name);
		writeFileSync(file, dress(readFileSync(file, 'utf8'), API_THEME));
	}
}

/**
 * Copies the fonts of the site to names that do not change. The names that Astro builds have a
 * hash, so `public/api-theme.css` cannot use them.
 */
function copyFonts(website) {
	const to = join(website, 'public', 'fonts');
	rmSync(to, { recursive: true, force: true });
	mkdirSync(to, { recursive: true });
	for (const font of ['fredoka', 'nunito', 'jetbrains-mono']) {
		cpSync(
			join(website, `node_modules/@fontsource-variable/${font}/files/${font}-latin-wght-normal.woff2`),
			join(to, `${font}.woff2`),
		);
	}
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
	const website = join(import.meta.dirname, '..');
	try {
		copyApi({ from: join(website, '..', 'target', 'unidoc'), to: join(website, 'public', 'api') });
		copyFonts(website);
	} catch (error) {
		console.error(error.message);
		process.exit(1);
	}
}
