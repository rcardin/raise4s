import { test } from 'node:test';
import assert from 'node:assert/strict';
import { execFileSync, spawnSync } from 'node:child_process';
import { cpSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { parse } from 'yaml';
import { repository } from './git-fixture.mjs';
import { tempDir } from './temp-dir.mjs';

const workflow = (name) =>
	parse(readFileSync(join(import.meta.dirname, '..', '..', '.github', 'workflows', name), 'utf8'));

const release = workflow('release.yml');
const { publish, 'site-build': build, 'site-deploy': deploy } = release.jobs;

/**
 * Evaluates the condition of a job. The operators in these conditions have the same meaning in a
 * workflow and in JavaScript. A real release is the only other way to see a wrong condition.
 */
function runs(job, { event, ref, needs = {}, cancelled = false }) {
	const expression = job.if.replace(/^\$\{\{(.*)\}\}$/s, '$1').replace(/\bneeds\.([\w-]+)/g, 'needs["$1"]');
	const github = { event_name: event, ref_name: ref };
	const contains = (text, part) => text.includes(part);
	return new Function('github', 'needs', 'contains', 'cancelled', `return (${expression})`)(
		github,
		Object.fromEntries(Object.entries(needs).map(([name, result]) => [name, { result }])),
		contains,
		() => cancelled,
	);
}

const usesOf = (job) => job.steps.map((step) => step.uses ?? '').filter(Boolean);
const indexOf = (job, part) => job.steps.findIndex((step) => JSON.stringify(step).includes(part));

test('only a release tag or a manual start runs the release workflow', () => {
	assert.deepEqual(Object.keys(release.on), ['push', 'workflow_dispatch']);
	assert.deepEqual(release.on.push, { tags: ['v*'] });
});

// The site shows released code. A manual start builds `main` only when the person asks for it.
test('a manual start builds the latest release unless the person selects main', () => {
	assert.deepEqual(release.on.workflow_dispatch.inputs.source, {
		description: 'What the site is built from',
		type: 'choice',
		options: ['release', 'main'],
		default: 'release',
	});
});

test('each tag publishes the library, release candidates included, and a manual start does not', () => {
	assert.ok(runs(publish, { event: 'push', ref: 'v0.6.0' }));
	assert.ok(runs(publish, { event: 'push', ref: 'v0.6.0-RC1' }));
	assert.ok(!runs(publish, { event: 'workflow_dispatch', ref: 'main' }));
});

test('the site build runs after a good publication of a stable tag and never after another result', () => {
	assert.equal(build.needs, 'publish');
	const push = (ref, result) => runs(build, { event: 'push', ref, needs: { publish: result } });
	assert.ok(push('v0.6.0', 'success'));
	assert.ok(!push('v0.6.0-RC1', 'success'));
	for (const result of ['failure', 'cancelled', 'skipped']) assert.ok(!push('v0.6.0', result), result);
});

test('the manual start builds the site from a branch with any name, when publish is skipped', () => {
	const manual = (ref, options) =>
		runs(build, { event: 'workflow_dispatch', ref, needs: { publish: 'skipped' }, ...options });
	assert.ok(manual('main'));
	assert.ok(manual('issue-146'));
	assert.ok(!manual('main', { cancelled: true }));
});

test('the deploy runs only after a good site build', () => {
	assert.equal(deploy.needs, 'site-build');
	const after = (result) =>
		runs(deploy, { event: 'push', ref: 'v0.6.0', needs: { 'site-build': result } });
	assert.ok(after('success'));
	for (const result of ['failure', 'cancelled', 'skipped']) assert.ok(!after(result), result);
});

const select = build.steps.findIndex(
	(step) => step.if === "github.event_name == 'workflow_dispatch' && inputs.source != 'main'",
);
const fromMain = build.steps.findIndex(
	(step) => step.if === "github.event_name == 'workflow_dispatch' && inputs.source == 'main'",
);

/** Runs the step of a manual start that builds `main`, started from the given branch. */
function buildMain(ref, curlExit = 0) {
	const cwd = repository({ tags: ['v0.5.0', 'v0.6.0'] });
	cpSync(join(import.meta.dirname, '..', 'bin'), join(cwd, 'website', 'bin'), { recursive: true });
	const fakes = tempDir();
	writeFileSync(join(fakes, 'curl'), `#!/bin/sh\nexit ${curlExit}\n`, { mode: 0o755 });
	const commit = () => execFileSync('git', ['rev-parse', 'HEAD'], { cwd, encoding: 'utf8' });
	const before = commit();
	// The runner starts a step with the same `-e` flag.
	const step = spawnSync('bash', ['-e', '-c', build.steps[fromMain].run], {
		cwd,
		encoding: 'utf8',
		env: { ...process.env, PATH: `${fakes}:${process.env.PATH}`, GITHUB_REF_NAME: ref },
	});
	return { ...step, moved: commit() !== before };
}

test('the source main builds the commit of main and does not move to a tag', () => {
	assert.notEqual(fromMain, -1);
	assert.ok(fromMain < indexOf(build, 'website/package.json'));
	const step = buildMain('main');
	assert.equal(step.status, 0, step.stderr);
	assert.ok(!step.moved);
});

test('the source main stops a start from another branch', () => {
	const step = buildMain('issue-146');
	assert.equal(step.status, 1);
	assert.equal(step.stdout, '::error::the source main needs a start from main, not from issue-146\n');
});

// The site of main names the latest release in its install lines, so that release must exist.
test('the source main stops when Maven Central does not have the release that the site names', () => {
	const step = buildMain('main', 22);
	assert.equal(step.status, 1);
	assert.match(step.stdout, /0\.6\.0 is not on Maven Central/);
});

/**
 * Runs the step that selects the release of a manual start, in a repository whose HEAD is not at the
 * latest tag. The fake `curl` ends with the given code, so the test does not need Maven Central.
 */
function selectRelease(curlExit) {
	const cwd = repository({ tags: ['v0.5.0'], unreachableTags: ['v0.6.0'] });
	cpSync(join(import.meta.dirname, '..', 'bin'), join(cwd, 'website', 'bin'), { recursive: true });
	const fakes = tempDir();
	writeFileSync(join(fakes, 'curl'), `#!/bin/sh\nexit ${curlExit}\n`, { mode: 0o755 });
	const commit = (ref) => execFileSync('git', ['rev-parse', `${ref}^{commit}`], { cwd, encoding: 'utf8' });

	const before = commit('HEAD');
	// The runner starts a step with the same `-e` flag.
	const step = spawnSync('bash', ['-e', '-c', build.steps[select].run], {
		cwd,
		encoding: 'utf8',
		env: { ...process.env, PATH: `${fakes}:${process.env.PATH}` },
	});
	return { ...step, before, after: commit('HEAD'), latest: commit('v0.6.0') };
}

test('the manual start moves to the latest release that Maven Central has', () => {
	const step = selectRelease(0);
	assert.equal(step.status, 0, step.stderr);
	assert.notEqual(step.before, step.latest);
	assert.equal(step.after, step.latest);
});

test('the manual start stops before the checkout when Maven Central does not have the release', () => {
	const step = selectRelease(22);
	assert.equal(step.status, 1);
	assert.equal(
		step.stdout,
		'::error::raise4s 0.6.0 is not on Maven Central: the site shows released versions only\n',
	);
	assert.equal(step.after, step.before);
});

test('the manual start selects the release before any build step', () => {
	assert.notEqual(select, -1);
	const guard = indexOf(build, 'website/package.json');
	assert.ok(select < guard);
	for (const part of ['sbt unidoc', 'npm ci', 'npm run build', 'upload-pages-artifact']) {
		assert.ok(indexOf(build, part) > guard, part);
	}
});

test('a release with no site stops the site build with a message that names the tag', () => {
	const { run } = build.steps[indexOf(build, 'website/package.json')];
	const cwd = repository({ tags: ['v0.5.0'] });
	// The runner starts a step with the same `-e` flag.
	const guard = () => spawnSync('bash', ['-e', '-c', run], { cwd, encoding: 'utf8' });

	const without = guard();
	assert.equal(
		without.stdout,
		'::error::v0.5.0 has no website/ directory, so there is no site to build\n',
	);
	assert.equal(without.status, 1);

	mkdirSync(join(cwd, 'website'));
	writeFileSync(join(cwd, 'website', 'package.json'), '{}');
	const withSite = guard();
	assert.equal(withSite.stdout, '');
	assert.equal(withSite.status, 0);
});

const tagCheck = build.steps.findIndex((step) => step.run?.includes('the pushed tag is'));

/** Runs the step that compares the pushed tag with the version of the site. */
function checkTag(tags, ref) {
	const cwd = join(repository({ tags }), 'website');
	cpSync(join(import.meta.dirname, '..', 'scripts'), join(cwd, 'scripts'), { recursive: true });
	// The runner starts a step with the same `-e` flag.
	return spawnSync('bash', ['-e', '-c', build.steps[tagCheck].run], {
		cwd,
		encoding: 'utf8',
		env: { ...process.env, GITHUB_REF_NAME: ref },
	});
}

test('a push checks the tag against the site version before anything is built or uploaded', () => {
	assert.notEqual(tagCheck, -1);
	assert.equal(build.steps[tagCheck].if, "github.event_name == 'push'");
	assert.equal(build.steps[tagCheck]['working-directory'], 'website');
	assert.ok(indexOf(build, 'website/package.json') < tagCheck);
	for (const part of ['sbt unidoc', 'upload-pages-artifact']) {
		assert.ok(indexOf(build, part) > tagCheck, part);
	}
});

test('a pushed tag that the site would not show stops the site build and names both versions', () => {
	const cases = [
		{ tags: ['v0.5.0', 'v0.6'], ref: 'v0.6', shown: 'v0.5.0' },
		{ tags: ['v0.7.0', 'v0.6.1'], ref: 'v0.6.1', shown: 'v0.7.0' },
	];
	for (const { tags, ref, shown } of cases) {
		const step = checkTag(tags, ref);
		assert.equal(
			step.stdout,
			`::error::the pushed tag is ${ref} but the site would show ${shown}: ` +
				'a release tag must be vX.Y.Z and the highest stable tag in its history\n',
		);
		assert.equal(step.status, 1);
	}
});

test('a pushed tag that the site shows passes the check', () => {
	const step = checkTag(['v0.5.0', 'v0.6.0'], 'v0.6.0');
	assert.equal(step.stdout, '');
	assert.equal(step.status, 0, step.stderr);
});

test('only the deploy job can write to Pages, and the site jobs use no secret', () => {
	assert.deepEqual(build.permissions, { contents: 'read' });
	assert.deepEqual(deploy.permissions, { pages: 'write', 'id-token': 'write' });
	assert.equal(release.permissions, undefined);
	assert.doesNotMatch(JSON.stringify([build, deploy]), /secrets/);
	assert.match(usesOf(deploy).join(), /^actions\/deploy-pages@/);
	assert.equal(deploy.environment.name, 'github-pages');
	assert.deepEqual(deploy.concurrency, { group: 'pages', 'cancel-in-progress': false });
});

test('the site job of the normal workflow checks the site and deploys nothing', () => {
	const { site } = workflow('scala.yml').jobs;
	assert.deepEqual(site.permissions, { contents: 'read' });
	assert.equal(site.steps[0].with['fetch-depth'], 0);
	const commands = site.steps.map((step) => step.run).filter(Boolean);
	assert.deepEqual(commands, ['sbt unidoc', 'npm ci', 'npm test', 'npm run build', 'npm run check']);
	assert.doesNotMatch(JSON.stringify(site), /pages|deploy|secrets/);
});
