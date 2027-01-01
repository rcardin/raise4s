import { test } from 'node:test';
import assert from 'node:assert/strict';
import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { copyApi, dress } from '../scripts/copy-api.mjs';
import { runScript, websiteCopy } from './script-fixture.mjs';
import { tempDir } from './temp-dir.mjs';

const href = '/raise4s/api-theme.css';
const link = `<link rel="stylesheet" href="${href}">`;

test('the stylesheet is the last element of the head', () => {
	const out = dress('<html><head><link href="a.css"></head><body></body></html>', href);
	assert.ok(out.includes(`<link href="a.css">${link}</head>`));
});

test('a page is dressed once', () => {
	const once = dress('<head></head>', href);
	assert.equal(dress(once, href), once);
});

test('a file with no head is left as it is', () => {
	assert.equal(dress('<svg></svg>', href), '<svg></svg>');
});

test('the copy replaces the old one and dresses each page', () => {
	const root = tempDir();
	const from = join(root, 'unidoc');
	const to = join(root, 'public', 'api');
	mkdirSync(join(from, 'in'), { recursive: true });
	writeFileSync(join(from, 'index.html'), '<head></head>');
	writeFileSync(join(from, 'in', 'member.html'), '<head></head>');
	writeFileSync(join(from, 'in', 'search.js'), '"</head>"');
	mkdirSync(to, { recursive: true });
	writeFileSync(join(to, 'removed.html'), 'old');

	for (const run of ['first', 'second']) {
		copyApi({ from, to });
		assert.ok(!existsSync(join(to, 'removed.html')), run);
		assert.equal(readFileSync(join(to, 'index.html'), 'utf8'), `<head>${link}</head>`, run);
		assert.equal(readFileSync(join(to, 'in', 'member.html'), 'utf8'), `<head>${link}</head>`, run);
		assert.equal(readFileSync(join(to, 'in', 'search.js'), 'utf8'), '"</head>"', run);
	}
	assert.equal(readFileSync(join(from, 'index.html'), 'utf8'), '<head></head>');
});

test('a link to a page of MUnit becomes plain text, and each other link stays', () => {
	const root = tempDir();
	const from = join(root, 'unidoc');
	const to = join(root, 'api');
	mkdirSync(join(from, 'in', 'rcard'), { recursive: true });
	const kept =
		'<a href="munit/Own.html">Own</a>' +
		'<a href="../../nope/Absent.html">Absent</a>' +
		'<a href="https://example.org/munit/x.html">x</a>';
	writeFileSync(
		join(from, 'in', 'rcard', 'a.html'),
		`<a href="../../munit/FunFixtures$FunFixture$.html" t="n">FunFixture</a>${kept}`,
	);

	copyApi({ from, to });

	assert.equal(readFileSync(join(to, 'in', 'rcard', 'a.html'), 'utf8'), `<a t="n">FunFixture</a>${kept}`);
});

test('an absent Scaladoc is an error that names the command to run', () => {
	const root = tempDir();
	const from = join(root, 'unidoc');
	assert.throws(() => copyApi({ from, to: join(root, 'api') }), {
		message: `no API docs at ${from}: run \`sbt unidoc\` at the repository root`,
	});
});

test('the command ends with 1 when the Scaladoc is absent, so that the build stops', () => {
	const website = websiteCopy();
	const run = runScript(website, 'copy-api.mjs');
	assert.equal(
		run.stderr,
		`no API docs at ${join(website, '..', 'target', 'unidoc')}: run \`sbt unidoc\` at the repository root\n`,
	);
	assert.equal(run.status, 1);
});
