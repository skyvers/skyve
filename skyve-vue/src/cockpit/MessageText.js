import { h } from 'vue';
import { parse } from './markdown.js';
import { recordUrl } from './server.js';
import { openRecord, browserClick } from './activity.js';

/**
 * The Vue nodes for inline nodes from parse(): text stays text, so nothing typed is ever read as HTML. A web link
 * opens in a new tab with no referrer; a record link goes to the record's router URL, opened as the Activity tab opens
 * one (the cancellable skyve-cockpit-open-record event).
 */
function render(nodes) {
	return nodes.map((node) => {
		if (typeof node === 'string') {
			return node;
		}
		if (node.type === 'code') {
			return h('code', { class: 'skyve-cockpit-code' }, node.text);
		}
		if (node.type === 'link') {
			if (node.record) {
				const record = node.record;
				return h('a', {
					class: 'skyve-cockpit-record',
					href: recordUrl(record),
					onClick(event) {
						if (!browserClick(event)) {
							event.preventDefault();
							openRecord(record);
						}
					}
				}, render(node.children));
			}
			return h('a', { class: 'skyve-cockpit-record', href: node.href, target: '_blank', rel: 'noopener noreferrer nofollow' }, render(node.children));
		}
		return h(node.type, render(node.children));
	});
}

/**
 * A message's text, rendered from the markdown subset (see markdown.js) as Vue nodes.
 */
export default function MessageText(props) {
	return h('div', { class: 'skyve-cockpit-message-text' }, parse(props.text).map((block) => {
		if (block.type === 'list') {
			return h(block.ordered ? 'ol' : 'ul', block.children.map((item) => h('li', render(item))));
		}
		return h('p', render(block.children));
	}));
}

MessageText.props = {
	/** The text as typed. */
	text: { type: String, required: true }
};
