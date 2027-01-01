import { test } from 'node:test';
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { chmodSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { repository } from './git-fixture.mjs';
import { tempDir } from './temp-dir.mjs';

const bin = (name) => join(import.meta.dirname, '..', 'bin', name);
const latestRelease = (tags) =>
	spawnSync(bin('latest-release'), { cwd: repository(tags), encoding: 'utf8' });

test('latest-release prints the highest stable tag, by number and not by text', () => {
	const run = latestRelease({ tags: ['v0.5.0', 'v0.10.0', 'v0.9.1'] });
	assert.equal(run.stdout, 'v0.10.0\n');
	assert.equal(run.status, 0);
});

test('latest-release ignores release candidates and tags that are not versions', () => {
	const run = latestRelease({ tags: ['v0.5.0', 'v0.6.0-RC1', 'v1.0.0-M1', 'vnext', 'docs', 'v1.2'] });
	assert.equal(run.stdout, 'v0.5.0\n');
});

test('latest-release looks at all the tags, not only at those that HEAD can reach', () => {
	const run = latestRelease({ tags: ['v0.5.0'], unreachableTags: ['v0.6.0'] });
	assert.equal(run.stdout, 'v0.6.0\n');
});

test('latest-release fails with a message when there is no stable tag', () => {
	const run = latestRelease({ tags: ['v0.6.0-RC1'] });
	assert.equal(run.status, 1);
	assert.equal(run.stdout, '');
	assert.equal(run.stderr, '::error::no stable release tag (vX.Y.Z) in this repository\n');
});

/** Runs check-published with a `curl` that prints its arguments and ends with the given code. */
function checkPublished(args, curlExit) {
	const dir = tempDir();
	writeFileSync(join(dir, 'curl'), `#!/bin/sh\necho "curl $*" >&2\nexit ${curlExit}\n`);
	chmodSync(join(dir, 'curl'), 0o755);
	return spawnSync(bin('check-published'), args, {
		encoding: 'utf8',
		env: { ...process.env, PATH: `${dir}:${process.env.PATH}` },
	});
}

test('check-published accepts a version that Maven Central has', () => {
	const run = checkPublished(['0.5.0'], 0);
	assert.equal(run.status, 0);
	assert.match(
		run.stderr,
		/https:\/\/repo1\.maven\.org\/maven2\/in\/rcard\/raise4s\/core_3\/0\.5\.0\/core_3-0\.5\.0\.pom/,
	);
});

test('check-published stops with an error line when the version is absent', () => {
	const run = checkPublished(['9.9.9'], 22);
	assert.equal(run.status, 1);
	assert.equal(
		run.stdout,
		'::error::raise4s 9.9.9 is not on Maven Central: the site shows released versions only\n',
	);
});

test('check-published needs a version', () => {
	for (const args of [[], ['']]) {
		const run = checkPublished(args, 0);
		assert.equal(run.status, 1);
		assert.equal(run.stderr, 'usage: check-published <version>\n');
	}
});
