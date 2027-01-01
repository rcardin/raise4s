import { execFileSync } from 'node:child_process';
import { tempDir } from './temp-dir.mjs';

// The settings of the user, such as commit hooks and signatures, must not change the fixture.
const settings = [
	'user.name=test',
	'user.email=test@example.org',
	'commit.gpgsign=false',
	'core.hooksPath=/dev/null',
].flatMap((setting) => ['-c', setting]);

const git = (cwd, ...args) =>
	execFileSync('git', [...settings, ...args], { cwd, encoding: 'utf8' });

/** A temporary repository, so that a test never adds a tag to the checkout that runs it. */
export function repository({ tags = [], unreachableTags = [] } = {}) {
	const cwd = tempDir();
	git(cwd, 'init', '--quiet');
	git(cwd, 'commit', '--quiet', '--allow-empty', '-m', 'first');
	for (const tag of tags) git(cwd, 'tag', '--no-sign', tag);
	if (unreachableTags.length > 0) {
		git(cwd, 'checkout', '--quiet', '--detach');
		git(cwd, 'commit', '--quiet', '--allow-empty', '-m', 'second');
		for (const tag of unreachableTags) git(cwd, 'tag', '--no-sign', tag);
		git(cwd, 'checkout', '--quiet', 'HEAD~1');
	}
	return cwd;
}
