import { existsSync, readdirSync, readFileSync } from 'node:fs';
import { join, relative, sep } from 'node:path';
import { fileURLToPath } from 'node:url';
import { gunzipSync } from 'node:zlib';
import { parse } from 'parse5';
import { API_THEME, stylesheetLink } from './copy-api.mjs';
import { VERSION_TOKEN } from './remark-version.mjs';
import { currentVersion } from './version.mjs';

const ORIGIN = 'https://rcardin.github.io';
const BASE = '/raise4s/';

const LANDING_TEXT = [
	'Typed errors,',
	'no wrappers.',
	'The Raise DSL for Scala 3. Your function returns the value and says which error it can raise. The compiler checks the rest.',
	'findUserById',
];
const LANDING_LINKS = [
	'tutorials/getting-started/',
	'how-to/handle-exceptions/',
	'explanation/the-raise-dsl/',
	'reference/modules/',
	'api/',
].map((path) => BASE + path);

/** The ids, the links and the visible text of one html page. */
function readPage(html) {
	const page = { ids: new Set(), links: [], text: '' };
	const visit = (node) => {
		const attributes = Object.fromEntries((node.attrs ?? []).map(({ name, value }) => [name, value]));
		if (attributes.id !== undefined) page.ids.add(attributes.id);
		// The canonical address of 404.html names a directory that a static site does not have.
		if (attributes.rel !== 'canonical') {
			for (const link of [attributes.href, attributes.src]) {
				if (link !== undefined) page.links.push(link);
			}
		}
		if (node.nodeName === '#text') page.text += node.value;
		if (node.nodeName !== 'script' && node.nodeName !== 'style') node.childNodes?.forEach(visit);
	};
	visit(parse(html));
	page.text = page.text.replace(/\s+/g, ' ');
	return page;
}

/** Checks the built site and returns one line for each problem. An empty list is a good site. */
export function checkDist({ dist, version }) {
	if (!existsSync(dist)) throw new Error(`no built site at ${dist}: run \`npm run build\` first`);

	// The set of names, and not the file system, decides if a target exists. The file system of a
	// developer can ignore the case of a name, and the server of GitHub Pages does not.
	const files = new Set(
		readdirSync(dist, { recursive: true, withFileTypes: true })
			.filter((entry) => entry.isFile())
			.map((entry) => relative(dist, join(entry.parentPath, entry.name)).split(sep).join('/')),
	);
	const read = (name) => readFileSync(join(dist, name));
	const pages = new Map();
	const pageOf = (name) => {
		if (!pages.has(name)) pages.set(name, readPage(read(name).toString()));
		return pages.get(name);
	};
	const problems = [];

	for (const name of files) {
		if (!/\.(html|js|json|pf_fragment)$/.test(name)) continue;
		const bytes = name.endsWith('.pf_fragment') ? gunzipSync(read(name)) : read(name);
		if (bytes.includes(VERSION_TOKEN)) problems.push(`${name}: contains the token ${VERSION_TOKEN}`);
	}

	const targetOf = (pathname) => {
		const path = decodeURIComponent(pathname).slice(BASE.length);
		const candidates = path === '' || path.endsWith('/') ? [] : [path, `${path}.html`];
		candidates.push(`${path.replace(/\/$/, '')}/index.html`.replace(/^\//, ''));
		return candidates.find((name) => files.has(name));
	};
	const checkLink = (from, link) => {
		const url = URL.parse(link, `${ORIGIN}${BASE}${from}`);
		if (url === null) return `broken link ${link}`;
		if (url.origin !== ORIGIN) return undefined;
		if (!url.pathname.startsWith(BASE)) return `link ${link} is outside the base path ${BASE}`;
		const target = targetOf(url.pathname);
		if (target === undefined) return `broken link ${link}`;
		const id = decodeURIComponent(url.hash.slice(1));
		if (id !== '' && target.endsWith('.html') && !pageOf(target).ids.has(id)) {
			return `broken link ${link}: ${target} has no element with this id`;
		}
		return undefined;
	};
	const checkLinks = (name, links) => {
		for (const link of new Set(links)) {
			const problem = checkLink(name, link);
			if (problem !== undefined) problems.push(`${name}: ${problem}`);
		}
	};

	for (const name of files) {
		if (name.endsWith('.html') && !name.startsWith('api/')) checkLinks(name, pageOf(name).links);
	}

	const requirePage = (name, texts, links = []) => {
		if (!files.has(name)) return problems.push(`${name}: is absent`);
		const page = pageOf(name);
		for (const text of texts) {
			if (!page.text.includes(text)) problems.push(`${name}: does not show ${text}`);
		}
		for (const link of links) {
			if (!page.links.includes(link)) problems.push(`${name}: has no link to ${link}`);
		}
	};
	const installLine = `"in.rcard.raise4s" %% "core" % "${version}"`;
	requirePage('index.html', [...LANDING_TEXT, installLine], LANDING_LINKS);
	requirePage('tutorials/getting-started/index.html', [installLine]);

	const theme = API_THEME.slice(BASE.length);
	for (const name of ['api/index.html', 'api/in/rcard/raise4s.html']) {
		if (!files.has(name)) problems.push(`${name}: is absent`);
		else if (!read(name).includes(stylesheetLink(API_THEME))) {
			problems.push(`${name}: has no link to the stylesheet ${API_THEME}`);
		}
	}
	if (!files.has(theme)) problems.push(`${theme}: is absent`);
	else {
		const urls = read(theme).toString().matchAll(/url\(["']?([^"')]+)["']?\)/g);
		checkLinks(theme, [...urls].map(([, url]) => url));
	}

	return problems;
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
	try {
		const dist = join(import.meta.dirname, '..', 'dist');
		const version = currentVersion();
		const problems = checkDist({ dist, version });
		if (problems.length > 0) {
			throw new Error(`the built site has problems:\n  ${problems.join('\n  ')}`);
		}
		console.log(`the site is complete and shows version ${version}`);
	} catch (error) {
		console.error(error.message);
		process.exit(1);
	}
}
