export const VERSION_TOKEN = '@VERSION@';

const VALUE_NODES = new Set(['text', 'inlineCode', 'code', 'html']);
const URL_NODES = new Set(['link', 'definition']);

/**
 * A remark plugin that writes the release version in place of `@VERSION@`. It runs before the
 * highlighter splits the code into tokens, so the token is still in one piece.
 */
export function remarkVersion({ version } = {}) {
	if (!version) throw new Error('remarkVersion needs the version that replaces ' + VERSION_TOKEN);
	const visit = (node) => {
		if (VALUE_NODES.has(node.type)) node.value = node.value.replaceAll(VERSION_TOKEN, version);
		if (URL_NODES.has(node.type)) node.url = node.url.replaceAll(VERSION_TOKEN, version);
		node.children?.forEach(visit);
	};
	return visit;
}
