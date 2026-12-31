import { mkdtempSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';

const dirs = [];
process.on('exit', () => dirs.forEach((dir) => rmSync(dir, { recursive: true, force: true })));

/** A temporary directory that the test process deletes when it ends. */
export function tempDir() {
	const dir = mkdtempSync(join(tmpdir(), 'raise4s-site-'));
	dirs.push(dir);
	return dir;
}
