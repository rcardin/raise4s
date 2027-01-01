const color = (foreground, ...scope) => ({ scope, settings: { foreground } });

/** A theme for the code blocks. The text of a type has the colour of the plain text. */
const theme = (type, { bg, fg, comment, keyword, ok, err }) => ({
	name: `raise4s-${type}`,
	type,
	colors: { 'editor.background': bg, 'editor.foreground': fg },
	tokenColors: [
		color(comment, 'comment', 'punctuation.definition.comment'),
		color(ok, 'string', 'constant.numeric', 'constant.language'),
		color(keyword, 'keyword', 'storage'),
		color(fg, 'keyword.operator', 'entity.name.class', 'entity.name.type'),
		// The names of the library that can raise.
		color(err, 'keyword.other.infix.raise4s', 'variable.other.object.raise4s'),
	],
});

/** The colours of the code blocks: the dark theme, then the light theme. */
export const codeThemes = [
	theme('dark', { bg: '#151b17', fg: '#e4ebe5', comment: '#8a988e', keyword: '#a7b5ab', ok: '#4ade80', err: '#ff7b76' }),
	theme('light', { bg: '#ffffff', fg: '#121714', comment: '#6b776f', keyword: '#55625a', ok: '#0a7a45', err: '#c4161c' }),
];

/**
 * Additions to the Scala grammar for the names of this library. `raises` and `mapTo` are infix
 * types, but a reader reads them as keywords. `Raise` before a dot is the object and not the type.
 */
export const raiseSyntax = {
	name: 'raise4s-syntax',
	scopeName: 'source.raise4s-injection',
	injectTo: ['source.scala'],
	injectionSelector: 'L:source.scala -comment -string -meta.import',
	patterns: [
		{ match: String.raw`(?<=\s)(?:raises|mapTo)(?=\s)`, name: 'keyword.other.infix.raise4s' },
		{ match: String.raw`\bRaise(?=\.)`, name: 'variable.other.object.raise4s' },
	],
	repository: {},
};
