import { test } from 'node:test';
import assert from 'node:assert/strict';
import { remarkVersion } from '../scripts/remark-version.mjs';

const tree = () => ({
	type: 'root',
	children: [
		{
			type: 'paragraph',
			children: [
				{ type: 'text', value: 'Use @VERSION@ or ' },
				{ type: 'inlineCode', value: '"core" % "@VERSION@"' },
			],
		},
		{
			type: 'code',
			lang: 'sbt',
			value: 'libraryDependencies += "in.rcard.raise4s" %% "core" % "@VERSION@"',
		},
		{ type: 'link', url: 'https://example.org/@VERSION@/', children: [] },
		{ type: 'definition', identifier: 'a', url: 'https://example.org/@VERSION@/' },
	],
});

test('the token is replaced in text, inline code, code blocks and link addresses', () => {
	const t = tree();
	remarkVersion({ version: '1.2.3' })(t);
	const json = JSON.stringify(t);
	assert.ok(!json.includes('@VERSION@'));
	assert.equal(json.split('1.2.3').length - 1, 5);
});

test('a plugin with no version is an error', () => {
	const refusal = { message: 'remarkVersion needs the version that replaces @VERSION@' };
	assert.throws(() => remarkVersion({}), refusal);
	assert.throws(() => remarkVersion(), refusal);
});
