import { test } from 'node:test';
import assert from 'node:assert/strict';
import { currentVersion, latestStable } from '../scripts/version.mjs';
import { repository } from './git-fixture.mjs';

const noReleaseTag = {
	message:
		'no release tag (v*) is reachable from this commit: ' +
		'fetch the tags (git fetch --tags) or use a full clone',
};

test('the highest stable tag wins, by number and not by text', () => {
	assert.equal(latestStable(['v0.5.0', 'v0.10.0', 'v0.9.1']), '0.10.0');
});

test('a release candidate is not a release', () => {
	assert.equal(latestStable(['v0.5.0', 'v0.6.0-RC1', 'v1.0.0-M1']), '0.5.0');
});

test('a tag that is not a version is ignored', () => {
	assert.equal(latestStable(['v0.5.0', 'vnext', 'docs', '']), '0.5.0');
});

test('no stable tag is an error that names the cause', () => {
	assert.throws(() => latestStable([]), noReleaseTag);
	assert.throws(() => latestStable(['v0.6.0-RC1']), noReleaseTag);
});

test('the current version comes only from the tags that HEAD can reach', () => {
	const cwd = repository({ tags: ['v0.5.0', 'v0.6.0-RC1'], unreachableTags: ['v0.7.0'] });
	assert.equal(currentVersion(cwd), '0.5.0');
});

test('a repository with no reachable stable tag has no current version', () => {
	const cwd = repository({ tags: ['v0.6.0-RC1'], unreachableTags: ['v0.7.0'] });
	assert.throws(() => currentVersion(cwd), noReleaseTag);
});
