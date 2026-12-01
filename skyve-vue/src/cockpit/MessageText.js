import { h } from 'vue';
import { parse } from './markdown.js';
import { recordUrl } from './server.js';
import { openRecord, browserClick } from './activity.js';
import { accessNote, isNowhere } from './access.js';

/**
 * A record link's nodes: its router URL, by the module that the server says it opens by (link, when the server says),
 * opened as the Activity tab opens a record (the cancellable skyve-cockpit-open-record event), or, for a document whose
 * records the user can open nowhere, its text; and after it, in brackets, what accessNote says of it.
 */
function renderRecord(typed, link, children) {
	const record = { ...typed, module: link?.module ?? typed.module };
	const note = accessNote(link);
	const shown = isNowhere(link) ? h('span', children) : h('a', {
		class: 'skyve-cockpit-record',
		href: recordUrl(record),
		onClick(event) {
			if (!browserClick(event)) {
				event.preventDefault();
				openRecord(record);
			}
		}
	}, children);
	return note ? [shown, ' ', h('span', { class: 'skyve-cockpit-row-detail' }, `(${note})`)] : shown;
}

/**
 * The Vue nodes for inline nodes from parse(): text stays text, so nothing typed is ever read as HTML. A web link
 * opens in a new tab with no referrer; a record link is renderRecord's, with links as in the component's prop.
 */
function render(nodes, links) {
	return nodes.map((node) => {
		if (typeof node === 'string') {
			return node;
		}
		if (node.type === 'code') {
			return h('code', { class: 'skyve-cockpit-code' }, node.text);
		}
		if (node.type === 'link') {
			const children = render(node.children, links);
			if (node.record) {
				return renderRecord(node.record, links[`${node.record.module}.${node.record.document}`], children);
			}
			return h('a', { class: 'skyve-cockpit-record', href: node.href, target: '_blank', rel: 'noopener noreferrer nofollow' }, children);
		}
		return h(node.type, render(node.children, links));
	});
}

/**
 * A message's text, rendered from the markdown subset (see markdown.js) as Vue nodes.
 */
export default function MessageText(props) {
	return h('div', { class: 'skyve-cockpit-message-text' }, parse(props.text).map((block) => {
		if (block.type === 'list') {
			return h(block.ordered ? 'ol' : 'ul', block.children.map((item) => h('li', render(item, props.links))));
		}
		return h('p', render(block.children, props.links));
	}));
}

MessageText.props = {
	/** The text as typed. */
	text: { type: String, required: true },
	/** The records its links name, by the "<module>.<document>" typed: the server's {module, document, access}. */
	links: { type: Object, default: () => ({}) }
};
