import { spawnSync } from 'node:child_process';
import { cpSync, mkdirSync, realpathSync, symlinkSync } from 'node:fs';
import { join } from 'node:path';
import { repository } from './git-fixture.mjs';

const site = join(import.meta.dirname, '..');

/**
 * A copy of the scripts in a repository with one release. The scripts find their input from their
 * own place, so a test that runs the real files would read the build output of the checkout.
 */
export function websiteCopy() {
	// A script compares its real path with its argument, and the temporary directory can be a link.
	const website = join(realpathSync(repository({ tags: ['v1.2.3'] })), 'website');
	mkdirSync(website);
	cpSync(join(site, 'scripts'), join(website, 'scripts'), { recursive: true });
	symlinkSync(join(site, 'node_modules'), join(website, 'node_modules'));
	return website;
}

/** Runs one script of the copy as `npm run` does, because CI sees only the exit code. */
export const runScript = (website, name) =>
	spawnSync(process.execPath, [join(website, 'scripts', name)], { cwd: website, encoding: 'utf8' });
