import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { join } from 'node:path';

const css = readFileSync(
	join(import.meta.dirname, '..', 'src', 'styles', 'custom.css'),
	'utf8',
).replace(/\/\*[\s\S]*?\*\//g, '');

/** The declarations of the rule with this selector. */
function rule(selector) {
	const start = css.indexOf(`\n${selector} {`);
	assert.notEqual(start, -1, `no rule for ${selector}`);
	return css.slice(css.indexOf('{', start) + 1, css.indexOf('}', start));
}

const twoColumns = '.sl-markdown-content tr:not(:has(> :nth-child(3)))';

// The names in the tables of the migration page are wider than the column of text. When they
// cannot break, the last column is cut at the edge of the page.
test('a long name in a table of two columns can break', () => {
	assert.match(rule(`${twoColumns} code`), /overflow-wrap: anywhere;/);
});

test('the box of a name in the last column has room for its own padding', () => {
	const code = rule('.sl-markdown-content :not(pre) > code:not(:where(.not-content *))');
	const [, side] = code.match(/padding: \S+ (\S+);/);
	assert.ok(rule(`${twoColumns} > td:last-child`).includes(`padding-inline-end: ${side};`));
});
