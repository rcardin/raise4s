import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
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

/** The files that have the new look. */
const rebuilt = ['src/styles/custom.css'];

/** The parts of the old look in this text: its fonts, its colours, its round and lifted shapes. */
function oldLook(text) {
	const code = text.replace(/\/\*[\s\S]*?\*\//g, '');
	const found = code.match(/Fredoka|Nunito|#ff6b6b|#1d1b3a|#ffd84d|box-shadow|rotate\(/gi) ?? [];
	const radii = [...code.matchAll(/border-?radius['"]?:\s*['"]?([^;,'"\n]+)/gi)];
	return [...found, ...radii.filter(([, value]) => value.trim() !== '0').map(([all]) => all)];
}

test('a rebuilt file has no part of the old look', () => {
	for (const path of rebuilt) assert.deepEqual(oldLook(read(path)), [], path);
});
