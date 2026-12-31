import { execFileSync } from 'node:child_process';

const STABLE = /^v(\d+)\.(\d+)\.(\d+)$/;

/**
 * The highest stable release among the tags, without the `v`.
 *
 * `bin/latest-release` uses the same rule for a stable tag. Keep the two the same.
 */
export function latestStable(tags) {
	const versions = tags
		.map((tag) => STABLE.exec(tag))
		.filter((match) => match !== null)
		.map((match) => match.slice(1).map(Number))
		.sort((a, b) => a[0] - b[0] || a[1] - b[1] || a[2] - b[2]);
	if (versions.length === 0) {
		throw new Error(
			'no release tag (v*) is reachable from this commit: ' +
				'fetch the tags (git fetch --tags) or use a full clone',
		);
	}
	return versions.at(-1).join('.');
}

/**
 * The version that the site shows. It reads only the tags that HEAD can reach, because the site
 * documents the code of this commit and not a later release.
 */
export function currentVersion(cwd = process.cwd()) {
	const tags = execFileSync('git', ['tag', '--list', 'v*', '--merged', 'HEAD'], {
		cwd,
		encoding: 'utf8',
	});
	return latestStable(tags.split('\n'));
}
