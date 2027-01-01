import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readdirSync, readFileSync } from 'node:fs';
import { join } from 'node:path';

const website = join(import.meta.dirname, '..');
const read = (path) => readFileSync(join(website, path), 'utf8');

/** The colours of the look: the dark value, then the light value. */
const tokens = {
	bg: ['#0e1210', '#f5f7f4'],
	surface: ['#151b17', '#ffffff'],
	line: ['#2c3830', '#cfd8d1'],
	text: ['#e4ebe5', '#121714'],
	'text-2': ['#c3cec6', '#3a453e'],
	muted: ['#a7b5ab', '#55625a'],
	ok: ['#4ade80', '#0a7a45'],
	err: ['#ff5c57', '#c4161c'],
	'err-text': ['#ff7b76', '#c4161c'],
	'ok-tint': ['#12261a', '#dff3e6'],
	'err-tint': ['#2c1514', '#fbe3e1'],
	'on-ok': ['#0e1210', '#ffffff'],
};

/** The declarations of the first rule that starts with this text. */
function block(css, start) {
	const at = css.indexOf(start);
	assert.notEqual(at, -1, `no rule starts with ${start}`);
	return css.slice(css.indexOf('{', at) + 1, css.indexOf('}', at));
}

// A token with no light value keeps its dark colour on a light page.
test('each token has its dark value and its light value', () => {
	const css = read('src/styles/custom.css');
	const dark = block(css, '\n:root,');
	const light = block(css, "\n:root[data-theme='light'],");
	for (const [name, [darkValue, lightValue]] of Object.entries(tokens)) {
		assert.ok(dark.includes(`--r4s-${name}: ${darkValue};`), `dark ${name}`);
		assert.ok(light.includes(`--r4s-${name}: ${lightValue};`), `light ${name}`);
	}
});

/** The files of the site that a person wrote: not the copied fonts, not the copied Scaladoc. */
function sources() {
	const written = /\.(css|astro|mjs|svg|mdx|md)$/;
	return ['src', 'public'].flatMap((root) =>
		readdirSync(join(website, root), { recursive: true })
			.map((name) => join(root, name))
			.filter((path) => written.test(path) && !/^public\/(fonts|api)\//.test(path)),
	);
}

/** The parts of the old look in this text: its fonts, its colours, its round and lifted shapes. */
function oldLook(text) {
	const code = text.replace(/\/\*[\s\S]*?\*\//g, '');
	const found = code.match(/Fredoka|Nunito|#ff6b6b|#1d1b3a|#ffd84d|box-shadow|rotate\(/gi) ?? [];
	const radii = [...code.matchAll(/border-?radius['"]?:\s*['"]?([^;,'"\n]+)/gi)];
	return [...found, ...radii.filter(([, value]) => value.trim() !== '0').map(([all]) => all)];
}

test('no file has a part of the old look', () => {
	const paths = sources();
	assert.ok(paths.includes('src/styles/custom.css'));
	for (const path of paths) assert.deepEqual(oldLook(read(path)), [], path);
});

/** The red `r` on a grid of pixels. */
const logo = 'M12 18h6v24h-6zM18 24h6v6h-6zM24 18h12v6H24z';

test('the site title and the favicon draw the same logo', () => {
	for (const path of ['src/components/SiteTitle.astro', 'public/favicon.svg']) {
		assert.ok(read(path).includes(`d="${logo}"`), path);
	}
});

// A browser tab can be light or dark, and the favicon cannot read the theme of the site.
test('the favicon has fixed colours for a light tab and a dark tab', () => {
	const icon = read('public/favicon.svg');
	assert.ok(icon.includes('fill="#1faa59"') && icon.includes('fill="#e03a3a"'));
});

// Green is the value and red is the error, in the code too. The names of the library that raise
// are red. A code block has the colours of the theme of the page.
test('the code has the colours of the two rails in the dark theme and in the light theme', async () => {
	const { codeThemes } = await import('../src/styles/code-theme.mjs');
	const expected = [
		['dark', '#151b17', '#e4ebe5', '#8a988e', '#a7b5ab', '#4ade80', '#ff7b76'],
		['light', '#ffffff', '#121714', '#6b776f', '#55625a', '#0a7a45', '#c4161c'],
	];
	assert.deepEqual(
		codeThemes.map((theme) => theme.type),
		['dark', 'light'],
	);
	for (const [index, [type, bg, fg, comment, keyword, ok, err]] of expected.entries()) {
		const theme = codeThemes[index];
		const of = (scope) => theme.tokenColors.findLast((t) => t.scope.includes(scope))?.settings.foreground;
		assert.equal(theme.colors['editor.background'], bg, type);
		assert.equal(theme.colors['editor.foreground'], fg, type);
		assert.equal(of('comment'), comment, type);
		assert.equal(of('keyword'), keyword, type);
		assert.equal(of('string'), ok, type);
		assert.equal(of('constant.numeric'), ok, type);
		assert.equal(of('entity.name.type'), fg, type);
		assert.equal(of('keyword.other.infix.raise4s'), err, type);
		assert.equal(of('variable.other.object.raise4s'), err, type);
	}
});

// The example is markup, so it must take its colours from the tokens to follow the theme.
test('the example of the landing page has no colour of its own', () => {
	const page = read('src/components/Landing.astro');
	assert.deepEqual(page.match(/#[0-9a-f]{6}\b/gi) ?? [], []);
});

test('the code of the Scaladoc pages is light in the light theme', () => {
	const css = read('public/api-theme.css');
	const light = block(css, '\n:root {');
	const dark = block(css, '\n:root.theme-dark {');
	assert.ok(light.includes('--code-syntax-highlighting-code-fg: #121714;'));
	assert.ok(light.includes('--r4s-code-bg: #ffffff;'));
	assert.ok(dark.includes('--code-syntax-highlighting-code-fg: #e4ebe5;'));
	assert.ok(dark.includes('--r4s-code-bg: #151b17;'));
});

test('the landing page has the rails diagram with a description', () => {
	const page = read('src/components/Landing.astro');
	assert.match(page, /<svg[^>]*viewBox="0 0 1160 170"[^>]*role="img"/);
	assert.ok(page.includes('At Raise.raise a switch sends the computation to the red rail.'));
	for (const label of ['findUserById', 'Raise.raise', 'recover', 'value: User', 'error: Error']) {
		assert.ok(page.includes(`>${label}</text>`), label);
	}
});

// Green and red have a meaning. A colour for each pillar would be decoration.
test('the pillars have no colour of their own', () => {
	assert.doesNotMatch(read('src/components/Landing.astro'), /color: '#/);
});

// Scaladoc marks its dark theme with a class. Its pages cannot read the tokens of the site.
test('the Scaladoc stylesheet has the light values and the dark values', () => {
	const css = read('public/api-theme.css');
	const dark = css.slice(css.indexOf(':root.theme-dark'));
	const light = css.slice(0, css.indexOf(':root.theme-dark'));
	assert.ok(light.includes('--background-default: #f5f7f4;'));
	assert.ok(light.includes('--text-primary: #121714;'));
	assert.ok(dark.includes('--background-default: #0e1210;'));
	assert.ok(dark.includes('--text-primary: #e4ebe5;'));
	assert.equal(css.match(/@font-face/g).length, 1);
});

// Starlight lifts the pagination links and the dialogs with a shadow. The look is flat.
test('the shadows of Starlight are off', () => {
	const dark = block(read('src/styles/custom.css'), '\n:root,');
	for (const size of ['sm', 'md', 'lg']) assert.ok(dark.includes(`--sl-shadow-${size}: none;`), size);
});

// Starlight and Expressive Code round these parts by themselves. No file of the site names them.
test('the parts that Starlight rounds are square', () => {
	const css = read('src/styles/custom.css').replace(/\/\*[\s\S]*?\*\//g, '');
	for (const part of [
		'starlight-menu-button button',
		'mobile-starlight-toc .toggle',
		'.expressive-code .frame',
		'.expressive-code pre',
		'.expressive-code .copy button',
		'.expressive-code .copy button div',
	]) {
		const at = css.indexOf(part);
		assert.notEqual(at, -1, `no rule for ${part}`);
		assert.ok(css.slice(at, css.indexOf('}', at)).includes('border-radius: 0;'), part);
	}
	assert.ok(block(css, '\n:root,').includes('--sl-search-corners: 0px;'));
});

// The drawing fits a wide screen with no scroll bar. On a phone it scrolls, and it stays large
// enough to read: 900 of 1160 units, with labels of 15 units, gives labels of 11 px or more.
test('the rails diagram fits a wide screen and stays readable on a narrow screen', () => {
	const svg = read('src/components/Landing.astro').match(/\.rails svg \{[^}]*\}/)[0];
	assert.match(svg, /width: 100%;/);
	assert.match(svg, /min-width: 900px;/);
	assert.match(svg, /font-size: 15px;/);
});
