import { cpSync, existsSync, mkdirSync, readdirSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { join, relative, sep } from 'node:path';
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

/**
 * Makes plain text of each link to MUnit, because Scaladoc writes a relative link for each inherited
 * MUnit type and the site has no page of MUnit. Only `munit/` is named here, so that the check of
 * the site still finds each other absent page.
 */
function unlinkMunit(html, name) {
	const api = 'https://api.invalid';
	return html.replace(/(<a\b[^>]*?) href="([^"]*)"/g, (anchor, start, href) => {
		const url = URL.parse(href, `${api}/${name}`);
		return url?.origin === api && url.pathname.startsWith('/munit/') ? start : anchor;
	});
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
		const name = relative(to, file).split(sep).join('/');
		writeFileSync(file, dress(unlinkMunit(readFileSync(file, 'utf8'), name), API_THEME));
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
