const color = (foreground, ...scope) => ({ scope, settings: { foreground } });

/** The colours of the code blocks, the same in the light theme and in the dark theme. */
export const codeTheme = {
	name: 'raise4s',
	type: 'dark',
	colors: { 'editor.background': '#1e1b4b', 'editor.foreground': '#e9e6ff' },
	tokenColors: [
		color('#8f8bc0', 'comment', 'punctuation.definition.comment'),
		color('#ffd84d', 'string'),
		color('#7ce7c4', 'constant.numeric', 'constant.language'),
		color('#ff8fab', 'keyword', 'storage'),
		color('#e9e6ff', 'keyword.operator'),
		color('#9dd0ff', 'entity.name.class', 'entity.name.type'),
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
