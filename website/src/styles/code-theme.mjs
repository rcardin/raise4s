const color = (foreground, ...scope) => ({ scope, settings: { foreground } });

/** The colours of the code blocks, the same in the light theme and in the dark theme. */
export const codeTheme = {
	name: 'raise4s',
	type: 'dark',
	colors: { 'editor.background': '#151b17', 'editor.foreground': '#e4ebe5' },
	tokenColors: [
		color('#8a988e', 'comment', 'punctuation.definition.comment'),
		color('#4ade80', 'string', 'constant.numeric', 'constant.language'),
		color('#a7b5ab', 'keyword', 'storage'),
		color('#e4ebe5', 'keyword.operator', 'entity.name.class', 'entity.name.type'),
		// The names of the library that can raise.
		color('#ff7b76', 'keyword.other.infix.raise4s', 'variable.other.object.raise4s'),
	],
};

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
