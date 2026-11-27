/**
 * The small markdown subset of a message (plan decision 27): emphasis (*one* or _one_), strong emphasis (**two** or
 * __two__), code (`backticks`), lists (lines starting "- ", "* ", "+ " or "1. ") and links ([text](destination) and bare
 * http: or https: addresses). The server stores what was typed; this reads it into a tree of nodes, and MessageText
 * renders the tree as Vue nodes, so every character typed ends up in a text node and nothing is ever parsed as HTML.
 *
 * A link's destination is kept only when it is an http: or https: address, or a Skyve record link (the router's
 * relative URL ?a=e&m=<module>&d=<document>&i=<bizId>); any other [text](destination) stays as the text typed.
 * A backslash before punctuation makes it literal.
 *
 * Nodes: {type: 'paragraph' | 'list', ordered, children} for blocks (a list's children are its items, each an array of
 * inline nodes); inline nodes are strings, {type: 'em' | 'strong', children}, {type: 'code', text} and
 * {type: 'link', href, record, children} where record is {module, document, bizId} for a record link, else null.
 */

/** How deep emphasis and links nest; deeper delimiters are text. */
const MAX_DEPTH = 4;
/** Characters a backslash makes literal. */
const ESCAPABLE = /[\\`*_[\]()#+\-.!>~|{}]/;
/** A list item's line: up to three spaces, its marker and a space or tab, then the item's text (its spaces trimmed). */
const BULLET = /^ {0,3}[-*+][ \t](.*)$/;
const NUMBERED = /^ {0,3}\d{1,9}[.)][ \t](.*)$/;
/** A bare address, from where it starts: http: or https:, up to whitespace or a character that cannot be in one. */
const BARE_URL = /https?:\/\/[^\s<>"'`]+/iy;
/** Punctuation that ends a sentence rather than the address it follows. */
const TRAILING = '.,;:!?)]}\'"';
/** A Skyve record link: the router's relative edit URL. */
const RECORD_LINK = /^\?a=e&m=(\w+)&d=(\w+)&i=([\w-]{1,36})$/;

/**
 * The record a link destination opens, {module, document, bizId}, or null when it is not a record link.
 */
export function recordOf(destination) {
	const match = RECORD_LINK.exec(destination);
	return match ? { module: match[1], document: match[2], bizId: match[3] } : null;
}

/**
 * Whether a destination is an http: or https: address.
 */
function isWebAddress(destination) {
	try {
		return /^https?:\/\//i.test(destination) && ['http:', 'https:'].includes(new URL(destination).protocol);
	}
	catch {
		return false;
	}
}

/**
 * Whether a link's destination is kept: a web address or a record link.
 */
function kept(destination) {
	return Boolean(recordOf(destination)) || isWebAddress(destination);
}

/**
 * A link node for a destination that is kept (see kept).
 */
function linkTo(destination, children) {
	return { type: 'link', href: destination, record: recordOf(destination), children };
}

/** Whether a character is whitespace, or there is none (the start or end of the text). */
function blank(c) {
	return (c === undefined) || /\s/.test(c);
}

/** Whether a character is a letter or digit (so an underscore beside it is inside a word, as in snake_case). */
function wordy(c) {
	return (c !== undefined) && /[\p{L}\p{N}]/u.test(c);
}

/** The length of the run of the character at i. */
function runAt(text, i) {
	let end = i;
	while (text[end] === text[i]) {
		end++;
	}
	return end - i;
}

/**
 * The code span that the run of backticks at i opens: {text, end}, or null when no run of the same length closes it.
 */
function codeAt(text, i) {
	const run = runAt(text, i);
	let j = text.indexOf('`', i + run);
	while (j >= 0) {
		const closing = runAt(text, j);
		if (closing === run) {
			return { text: text.substring(i + run, j), end: j + run };
		}
		j = text.indexOf('`', j + closing);
	}
	return null;
}

/** Whether the run of n delimiter characters at i can open emphasis: something follows it, not inside a word for _. */
function canOpen(text, i, n) {
	return !blank(text[i + n]) && ((text[i] !== '_') || !wordy(text[i - 1]));
}

/** Whether the run of n delimiter characters at i can close emphasis: it follows something, not inside a word for _. */
function canClose(text, i, n) {
	return !blank(text[i - 1]) && ((text[i] !== '_') || !wordy(text[i + n]));
}

/**
 * Where reading goes on after an escaped character or a code span at i, or -1 when there is neither there.
 */
function skipAt(text, i) {
	if (text[i] === '\\') {
		return i + 2;
	}
	if (text[i] !== '`') {
		return -1;
	}
	// an unmatched run is skipped whole: none of its backticks opens a span (so a long run is not read again from each)
	return codeAt(text, i)?.end ?? (i + runAt(text, i));
}

/**
 * Pairs the run of delimiter characters at i, for single and for double delimiters (see pairUp): it closes the latest
 * run of its kind open, or is pushed as open.
 */
function pairRun(text, i, run, stacks, pairs) {
	for (const length of [1, 2]) {
		const fits = (length === 1) ? ((run % 2) === 1) : (run >= 2);
		const key = `${text[i]}${length}`;
		const stack = stacks.get(key) ?? [];
		stacks.set(key, stack);
		if (fits && stack.length && canClose(text, i, run)) {
			pairs.set(`${length}:${stack.pop()}`, i + run - length);
		}
		else if (fits && canOpen(text, i, run)) {
			stack.push(i);
		}
	}
}

/**
 * Pairs the emphasis delimiters of a text, in one pass: a map from "<length>:<index of the opening run>" to the index
 * of the closing delimiter's first character, for single (*, _) and double (**, __) delimiters of each character. A
 * single delimiter's runs are those of odd length (a closer is a run's last character: "*a **b***" closes on its last
 * star), a double's those of two or more (a closer is a run's last two). Each kind keeps a stack of open runs: a run
 * that can close closes the latest one open, otherwise one that can open is pushed, so "*a *b* c*" pairs its inner
 * stars and then its outer ones, and an opener left on the stack is text. Code spans and escaped characters are
 * skipped.
 */
function pairUp(text) {
	const pairs = new Map();
	const stacks = new Map();
	let i = 0;
	while (i < text.length) {
		const skipped = skipAt(text, i);
		if (skipped >= 0) {
			i = skipped;
		}
		else if ((text[i] === '*') || (text[i] === '_')) {
			const run = runAt(text, i);
			pairRun(text, i, run, stacks, pairs);
			i += run;
		}
		else {
			i++;
		}
	}
	return pairs;
}

/**
 * The index of the first unescaped character c at or after from, or the text's length when there is none. The last
 * answer for each character is kept in the reading's context: every bracket before a "]" finds that same "]", so each
 * stretch of the text is searched once and a text of many brackets is read in linear time.
 */
function nextOf(context, c, from) {
	const known = context.next[c];
	if (known && (from >= known.from) && (from <= known.at)) {
		return known.at;
	}
	const { text } = context;
	let at = from;
	while ((at < text.length) && (text[at] !== c)) {
		at += (text[at] === '\\') ? 2 : 1;
	}
	at = Math.min(at, text.length);
	context.next[c] = { from, at };
	return at;
}

/**
 * A [text](destination) link starting at i: {label, destination, end}, or null when the text there is not one.
 */
function bracketLinkAt(context, i) {
	const { text } = context;
	const j = nextOf(context, ']', i + 1);
	if ((j >= text.length) || (text[j + 1] !== '(')) {
		return null;
	}
	const close = nextOf(context, ')', j + 2);
	if (close >= text.length) {
		return null;
	}
	const destination = text.substring(j + 2, close);
	return /\s/.test(destination) ? null : { label: text.substring(i + 1, j), destination, end: close + 1 };
}

/*
 * The readers of inline text: each takes the reading's context ({text, depth, inLink, pairs}) and an index, and answers
 * what is there, {node, end} or {plain, end} (text to keep as it is), or null when it reads nothing there.
 */

/** A backslash before punctuation: the punctuation, as text. */
function readEscape({ text }, i) {
	return ((text[i] === '\\') && ESCAPABLE.test(text[i + 1] ?? '')) ? { plain: text[i + 1], end: i + 2 } : null;
}

/** A code span; or an unmatched run of backticks, whole, as text (none of its backticks opens a span). */
function readCode({ text }, i) {
	if (text[i] !== '`') {
		return null;
	}
	const code = codeAt(text, i);
	if (code) {
		return { node: { type: 'code', text: code.text }, end: code.end };
	}
	const run = runAt(text, i);
	return { plain: text.substring(i, i + run), end: i + run };
}

/**
 * A [text](destination) link to a destination kept (see kept), not inside a link and not too deep. The destination is
 * judged before the text is read, so text that will not be a link is not read twice.
 */
function readLink(context, i) {
	const { text, depth, inLink } = context;
	if ((text[i] !== '[') || inLink || (depth >= MAX_DEPTH)) {
		return null;
	}
	const found = bracketLinkAt(context, i);
	if (!found || !kept(found.destination)) {
		return null;
	}
	return { node: linkTo(found.destination, inline(found.label, depth + 1, true)), end: found.end };
}

/** A bare http: or https: address, not inside a word or a link, less the punctuation that ends a sentence after it. */
function readBareLink({ text, inLink }, i) {
	if (((text[i] !== 'h') && (text[i] !== 'H')) || inLink || wordy(text[i - 1])) {
		return null;
	}
	BARE_URL.lastIndex = i;
	let address = BARE_URL.exec(text)?.[0] ?? '';
	while (address && TRAILING.includes(address.at(-1))) {
		address = address.slice(0, -1);
	}
	return (address && kept(address)) ? { node: linkTo(address, [address]), end: i + address.length } : null;
}

/** Emphasis, as paired by pairUp; or a run of delimiters that opens none, whole, as text. Not too deep. */
function readEmphasis({ text, depth, inLink, pairs }, i) {
	if (((text[i] !== '*') && (text[i] !== '_')) || (depth >= MAX_DEPTH)) {
		return null;
	}
	const run = runAt(text, i);
	for (const length of (run >= 2) ? [2, 1] : [1]) {
		const close = pairs.get(`${length}:${i}`);
		if (close !== undefined) {
			const type = (length === 2) ? 'strong' : 'em';
			return { node: { type, children: inline(text.substring(i + length, close), depth + 1, inLink) }, end: close + length };
		}
	}
	return { plain: text.substring(i, i + run), end: i + run };
}

/** The readers, tried in order at each index; a character none of them reads is text. */
const READERS = [readEscape, readCode, readLink, readBareLink, readEmphasis];

/**
 * What is at an index of inline text: the first reader's answer, or the character as text.
 */
function readAt(context, i) {
	for (const reader of READERS) {
		const read = reader(context, i);
		if (read) {
			return read;
		}
	}
	return { plain: context.text[i], end: i + 1 };
}

/**
 * Reads inline text into nodes. depth counts the emphasis and links around it; inLink stops a link inside a link.
 */
function inline(text, depth, inLink) {
	const context = { text, depth, inLink, pairs: pairUp(text), next: {} };
	const nodes = [];
	let plain = '';
	let i = 0;
	while (i < text.length) {
		const read = readAt(context, i);
		if (read.node) {
			if (plain) {
				nodes.push(plain);
				plain = '';
			}
			nodes.push(read.node);
		}
		else {
			plain += read.plain;
		}
		i = read.end;
	}
	if (plain) {
		nodes.push(plain);
	}
	return nodes;
}

/**
 * A message's text as blocks: runs of list lines become lists (bulleted or numbered, by their first line), and the
 * lines between them paragraphs, which keep their line breaks (shown with white-space: pre-wrap) but not the blank
 * lines at their ends.
 */
export function parse(text) {
	const blocks = [];
	let lines = [];
	const flush = () => {
		const first = lines.findIndex((line) => line.trim());
		if (first >= 0) {
			const last = lines.findLastIndex((line) => line.trim());
			blocks.push({ type: 'paragraph', children: inline(lines.slice(first, last + 1).join('\n'), 0, false) });
		}
		lines = [];
	};
	for (const line of (text ?? '').split(/\r\n|\r|\n/)) {
		const bullet = BULLET.exec(line);
		const numbered = bullet ? null : NUMBERED.exec(line);
		const item = bullet ?? numbered;
		if (item) {
			const ordered = Boolean(numbered);
			let list = blocks.at(-1);
			if (lines.length || (list?.type !== 'list') || (list.ordered !== ordered)) {
				flush();
				list = { type: 'list', ordered, children: [] };
				blocks.push(list);
			}
			list.children.push(inline(item[1].trimStart(), 0, false));
		}
		else {
			lines.push(line);
		}
	}
	flush();
	return blocks;
}
