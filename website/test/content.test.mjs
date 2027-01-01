import { test } from 'node:test';
import assert from 'node:assert/strict';
import { existsSync, readdirSync, readFileSync } from 'node:fs';
import { join, relative } from 'node:path';

const website = join(import.meta.dirname, '..');
const repository = join(website, '..');
const docs = join(website, 'src', 'content', 'docs');

const pages = readdirSync(docs, { recursive: true })
	.filter((name) => name.endsWith('.md'))
	.map((name) => join(docs, name));
const readmes = ['.', 'cats-raise4s', 'munit-raise4s', 'scalatest-raise4s'].map((directory) =>
	join(repository, directory, 'README.md'),
);
const read = (file) => readFileSync(file, 'utf8');
const nameOf = (file) => relative(repository, file);

/** The code blocks and the paragraphs of a file, without the headings and the front matter. */
function blocks(file) {
	const text = read(file).replace(/^---\n[\s\S]*?\n---\n/, '');
	const code = /^```\w*\n([\s\S]*?)^```$/gm;
	return [
		...[...text.matchAll(code)].map(([, body]) => body),
		...text.replace(code, '').split(/\n{2,}/),
	]
		.map((block) => block.trim())
		.filter((block) => block !== '' && !block.startsWith('#'));
}

test('no install line has a version that somebody typed', () => {
	for (const file of [...pages, ...readmes]) {
		assert.doesNotMatch(read(file), /% "\d+\.\d+\.\d+/, nameOf(file));
	}
});

test('no page has a heading of the first level, because Starlight writes the title', () => {
	for (const file of pages) {
		const prose = read(file).replace(/^```[\s\S]*?^```$/gm, '');
		assert.doesNotMatch(prose, /^# /m, nameOf(file));
	}
});

test('a code example and a paragraph are in one place only', () => {
	const places = new Map();
	for (const file of [...pages, ...readmes]) {
		for (const block of new Set(blocks(file))) {
			// The badges are the same in each README, and a short line only introduces a code example.
			if (block.startsWith('![') || block.length < 40) continue;
			const other = places.get(block);
			assert.equal(other, undefined, `${nameOf(file)} repeats a block of ${other}: ${block}`);
			places.set(block, nameOf(file));
		}
	}
});

test('each link from a README to the site has a page', () => {
	for (const file of readmes) {
		const links = [...read(file).matchAll(/https:\/\/rcardin\.github\.io\/raise4s\/([\w./-]*?)\/?[>)]/g)];
		assert.notEqual(links.length, 0, nameOf(file));
		for (const [, slug] of links) {
			assert.ok(slug === '' || existsSync(join(docs, `${slug}.md`)), `${nameOf(file)}: ${slug}`);
		}
	}
});
