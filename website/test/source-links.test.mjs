import { test } from 'node:test';
import assert from 'node:assert/strict';
import { existsSync, readdirSync, readFileSync } from 'node:fs';
import { join } from 'node:path';

const repository = join(import.meta.dirname, '..', '..');
const unidoc = join(repository, 'target', 'unidoc');

// The pages of the site need no Scaladoc, so a checkout without it can still run the unit tests.
const skip = existsSync(join(unidoc, 'index.html')) ? false : 'run `sbt unidoc` at the repository root';

test('each source link of the Scaladoc names a file of this repository at the revision of the version', { skip }, () => {
	const paths = new Set();
	const revisions = new Set();
	for (const name of readdirSync(unidoc, { recursive: true }).filter((it) => it.endsWith('.html'))) {
		const html = readFileSync(join(unidoc, name), 'utf8');
		for (const [, revision, path] of html.matchAll(/github\.com\/rcardin\/raise4s\/blob\/([^/"]+)\/([^"#]+)/g)) {
			revisions.add(revision);
			paths.add(path);
		}
	}
	// Members that come from Cats, MUnit and the Scala library have sources in other repositories.
	assert.deepEqual([...paths].filter((path) => !existsSync(join(repository, path))), []);
	for (const module of ['core', 'cats-raise4s', 'munit-raise4s', 'scalatest-raise4s']) {
		assert.ok([...paths].some((path) => path.startsWith(`${module}/`)), `no source link to ${module}`);
	}
	// Only a release has a tag. A link to the tag of any other version answers 404, and a release that
	// links to `main` shows code that moved on.
	const [, version] = readFileSync(join(unidoc, 'index.html'), 'utf8').match(/class="projectVersion">([^<]+)</);
	assert.deepEqual([...revisions], [/^\d+\.\d+\.\d+$/.test(version) ? `v${version}` : 'main']);
});
