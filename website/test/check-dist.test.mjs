import { test } from 'node:test';
import assert from 'node:assert/strict';
import { cpSync, mkdirSync, rmSync, writeFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { gzipSync } from 'node:zlib';
import { checkDist } from '../scripts/check-dist.mjs';
import { runScript, websiteCopy } from './script-fixture.mjs';
import { tempDir } from './temp-dir.mjs';

const apiPage = '<head><link rel="stylesheet" href="/raise4s/api-theme.css"></head>';
const page = (body) => `<!doctype html><html><head></head><body>${body}</body></html>`;

const landing = page(`
	<h1 id="_top">Typed errors,<br><span>no wrappers.</span></h1>
	<p>The Raise DSL for Scala 3. Your function returns the value and says which error it can
	raise. The compiler checks the rest.</p>
	<a href="/raise4s/tutorials/getting-started/">Get started</a>
	<a href="/raise4s/api/">API</a>
	<code>"in.rcard.raise4s" %% "core" % "1.2.3"</code>
	<pre><span>def</span> findUserById(id: String)</pre>
	<a href="/raise4s/how-to/handle-exceptions/">Find a guide</a>
	<a href="/raise4s/explanation/the-raise-dsl/">Read the ideas</a>
	<a href="/raise4s/reference/modules/">Open the reference</a>
`);

/** The smallest site that passes, with the given files on top. `null` removes a file. */
function site(changes = {}) {
	const dist = tempDir();
	const files = {
		'index.html': landing,
		'tutorials/getting-started/index.html': page(
			'<pre>"in.rcard.raise4s" %% <span>"core"</span> % <span>"1.2.3"</span></pre>',
		),
		'how-to/handle-exceptions/index.html': page('<h2 id="fatal-errors">Fatal errors</h2>'),
		'explanation/the-raise-dsl/index.html': page(''),
		'reference/modules/index.html': page(''),
		'api/index.html': apiPage,
		'api/in/rcard/raise4s.html': apiPage,
		'api-theme.css': '@font-face { src: url("fonts/nunito.woff2") }',
		'fonts/nunito.woff2': '',
		...changes,
	};
	for (const [name, content] of Object.entries(files)) {
		if (content === null) continue;
		mkdirSync(dirname(join(dist, name)), { recursive: true });
		writeFileSync(join(dist, name), content);
	}
	return dist;
}

const problems = (changes) => checkDist({ dist: site(changes), version: '1.2.3' });
const withBody = (body) => ({ 'reference/modules/index.html': page(body) });

test('a complete site has no problem', () => {
	assert.deepEqual(problems(), []);
});

test('the version token is found in each kind of file that a reader can receive', () => {
	const fragment = gzipSync('pagefind_dcd{"content":"use @VERSION@"}');
	const names = ['how-to/x/index.html', 'a.js', 'b.json', 'api/c.js', 'pagefind/fragment/en.pf_fragment'];
	for (const name of names) {
		const content = name.endsWith('.pf_fragment') ? fragment : '@VERSION@';
		assert.deepEqual(problems({ [name]: content }), [`${name}: contains the token @VERSION@`]);
	}
});

test('the landing page and the getting started page show the current version', () => {
	const old = (html) => html.replace('1.2.3', '1.2.2');
	assert.deepEqual(problems({ 'index.html': old(landing) }), [
		'index.html: does not show "in.rcard.raise4s" %% "core" % "1.2.3"',
	]);
	assert.deepEqual(problems({ 'tutorials/getting-started/index.html': page('"core" % "1.2.2"') }), [
		'tutorials/getting-started/index.html: does not show "in.rcard.raise4s" %% "core" % "1.2.3"',
	]);
});

test('the landing page has its headline, its sentence, its example and its links', () => {
	const sentence =
		'The Raise DSL for Scala 3. Your function returns the value and says which error it can raise. The compiler checks the rest.';
	for (const [part, problem] of [
		['Typed errors,', 'does not show Typed errors,'],
		['no wrappers.', 'does not show no wrappers.'],
		['The compiler checks the rest.', `does not show ${sentence}`],
		['findUserById', 'does not show findUserById'],
		['/raise4s/tutorials/getting-started/', 'has no link to /raise4s/tutorials/getting-started/'],
		['/raise4s/api/', 'has no link to /raise4s/api/'],
		['/raise4s/how-to/handle-exceptions/', 'has no link to /raise4s/how-to/handle-exceptions/'],
		['/raise4s/explanation/the-raise-dsl/', 'has no link to /raise4s/explanation/the-raise-dsl/'],
		['/raise4s/reference/modules/', 'has no link to /raise4s/reference/modules/'],
	]) {
		assert.deepEqual(problems({ 'index.html': landing.replace(part, '') }), [`index.html: ${problem}`]);
	}
});

test('a link to an absent page is named, in any element', () => {
	for (const [body, link] of [
		['<a href="/raise4s/how-to/nope/">x</a>', '/raise4s/how-to/nope/'],
		['<a href="../../how-to/nope/">x</a>', '../../how-to/nope/'],
		['<a href=/raise4s/how-to/nope/>x</a>', '/raise4s/how-to/nope/'],
		['<img src="/raise4s/how-to/nope/">', '/raise4s/how-to/nope/'],
		[
			'<a href="https://rcardin.github.io/raise4s/how-to/nope/">x</a>',
			'https://rcardin.github.io/raise4s/how-to/nope/',
		],
	]) {
		assert.deepEqual(problems(withBody(body)), [`reference/modules/index.html: broken link ${link}`]);
	}
});

test('a link that ignores the base path is a problem, also when the page exists', () => {
	assert.deepEqual(problems(withBody('<a href="/how-to/handle-exceptions/">x</a>')), [
		'reference/modules/index.html: link /how-to/handle-exceptions/ is outside the base path /raise4s/',
	]);
});

test('a fragment must name an element of the target page', () => {
	assert.deepEqual(problems(withBody('<a href="/raise4s/how-to/handle-exceptions/#fatal-errors">x</a>')), []);
	assert.deepEqual(problems(withBody('<h2 id="here">x</h2><a href="#here">x</a>')), []);
	assert.deepEqual(problems(withBody('<a href="#nope">x</a>')), [
		'reference/modules/index.html: broken link #nope: reference/modules/index.html has no element with this id',
	]);
	assert.deepEqual(problems(withBody('<a href="/raise4s/how-to/handle-exceptions/#nope">x</a>')), [
		'reference/modules/index.html: broken link /raise4s/how-to/handle-exceptions/#nope: how-to/handle-exceptions/index.html has no element with this id',
	]);
});

test('a link to another site, a mail address or a data URL is not checked', () => {
	const body = '<a href="https://example.org/x">x</a><a href="mailto:a@b.c">x</a><img src="data:,">';
	assert.deepEqual(problems(withBody(body)), []);
});

test('text that looks like a link is not a link', () => {
	const body = '<pre>&lt;a href="/nope/"&gt;</pre><script>const a = \'<a href="/nope/">\'</script>';
	assert.deepEqual(problems(withBody(body)), []);
});

test('a broken link inside a Scaladoc page is named', () => {
	assert.deepEqual(problems({ 'api/x.html': '<a href="nope.html">x</a>' }), [
		'api/x.html: broken link nope.html',
	]);
});

test('the Scaladoc pages and their stylesheet must be there', () => {
	for (const name of ['api/index.html', 'api/in/rcard/raise4s.html', 'api-theme.css']) {
		assert.ok(problems({ [name]: null }).includes(`${name}: is absent`), name);
	}
	for (const name of ['api/index.html', 'api/in/rcard/raise4s.html']) {
		assert.deepEqual(problems({ [name]: '<head></head>' }), [
			`${name}: has no link to the stylesheet /raise4s/api-theme.css`,
		]);
	}
});

test('the fonts of the Scaladoc stylesheet must be there', () => {
	assert.deepEqual(problems({ 'fonts/nunito.woff2': null }), [
		'api-theme.css: broken link fonts/nunito.woff2',
	]);
});

test('an absent dist directory is an error that names the command to run', () => {
	const dist = tempDir();
	rmSync(dist, { recursive: true });
	assert.throws(() => checkDist({ dist, version: '1.2.3' }), {
		message: `no built site at ${dist}: run \`npm run build\` first`,
	});
});

/** Runs the command of `npm run check` on a site with the given changes. */
function check(changes) {
	const website = websiteCopy();
	cpSync(site(changes), join(website, 'dist'), { recursive: true });
	return runScript(website, 'check-dist.mjs');
}

test('the command ends with 0 and names the version when the site is complete', () => {
	const run = check();
	assert.equal(run.stderr, '');
	assert.equal(run.stdout, 'the site is complete and shows version 1.2.3\n');
	assert.equal(run.status, 0);
});

test('the command ends with 1 and names the file when the site has a problem', () => {
	const run = check({ 'a.js': '@VERSION@' });
	assert.equal(run.stderr, 'the built site has problems:\n  a.js: contains the token @VERSION@\n');
	assert.equal(run.stdout, '');
	assert.equal(run.status, 1);
});
