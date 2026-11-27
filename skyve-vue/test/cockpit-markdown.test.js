// @vitest-environment jsdom
// The messages' markdown subset (plan decision 27), src/cockpit/markdown.js, and its rendering, MessageText.js: what
// was typed is read into nodes and rendered as Vue nodes, so every character typed is text. Links keep only http:,
// https: and Skyve record destinations; anything else stays as typed. Nothing typed becomes an element of its own.
import { afterEach, describe, expect, it, vi } from 'vitest';
import { createApp, h } from 'vue';
import { parse } from '../src/cockpit/markdown.js';
import MessageText from '../src/cockpit/MessageText.js';

/** The inline nodes of a one-paragraph message. */
const inline = (text) => {
    const blocks = parse(text);
    expect(blocks).toHaveLength(1);
    expect(blocks[0].type).toBe('paragraph');
    return blocks[0].children;
};

let apps = [];

/** Renders a message's text into a fresh element, and answers the element. */
function render(text) {
    const element = document.createElement('div');
    document.body.append(element);
    const app = createApp({ render: () => h(MessageText, { text }) });
    app.mount(element);
    apps.push(app);
    return element;
}

afterEach(() => {
    apps.forEach((app) => app.unmount());
    apps = [];
    document.body.innerHTML = '';
    vi.restoreAllMocks();
});

describe('emphasis', () => {
    it('reads *one* and _one_ as emphasis, **two** and __two__ as strong', () => {
        expect(inline('a *b* _c_ **d** __e__')).toEqual(['a ', { type: 'em', children: ['b'] }, ' ', { type: 'em', children: ['c'] }, ' ',
            { type: 'strong', children: ['d'] }, ' ', { type: 'strong', children: ['e'] }]);
    });

    it('nests emphasis in strong, strong in emphasis, and both at once', () => {
        expect(inline('**bold *italic***')).toEqual([{ type: 'strong', children: ['bold ', { type: 'em', children: ['italic'] }] }]);
        expect(inline('*it **bold** it*')).toEqual([{ type: 'em', children: ['it ', { type: 'strong', children: ['bold'] }, ' it'] }]);
        expect(inline('***both***')).toEqual([{ type: 'strong', children: [{ type: 'em', children: ['both'] }] }]);
    });

    it('pairs an inner opener with the first closer, leaving an outer opener with none as text', () => {
        expect(inline('*a *b*')).toEqual(['*a ', { type: 'em', children: ['b'] }]);
        expect(inline('*a *b* c*')).toEqual([{ type: 'em', children: ['a ', { type: 'em', children: ['b'] }, ' c'] }]);
    });

    it('leaves underscores inside words, delimiters with spaces inside, and unclosed ones as typed', () => {
        expect(inline('snake_case_name')).toEqual(['snake_case_name']);
        expect(inline('2 * 3 * 4')).toEqual(['2 * 3 * 4']);
        expect(inline('*open and **open')).toEqual(['*open and **open']);
        expect(inline('** spaced **')).toEqual(['** spaced **']);
    });

    it('takes a backslash before punctuation literally', () => {
        expect(inline('\\*not em\\* and \\[not](https://x.org)')).toEqual(['*not em* and [not](', { type: 'link', href: 'https://x.org', record: null, children: ['https://x.org'] }, ')']);
    });

    it('stops nesting four deep: deeper delimiters are text', () => {
        const node = inline('*a _b *c _d *e* d_ c* b_ a*')[0];
        let depth = 0;
        let at = node;
        while (at?.type === 'em') {
            depth++;
            at = at.children.find((child) => typeof child === 'object');
        }
        expect(depth).toBe(4);
    });

});

describe('adversarial text', () => {
    // A message of 8,000 characters (the limit) built to make a reader search the rest of the text from every position:
    // each reads in linear time (a few milliseconds each here), so all of them together stay far inside a bound that
    // only quadratic reading (hundreds of milliseconds each, as before) would come near.
    const inputs = {
        brackets: '['.repeat(8000),
        bracketsWithText: '[a'.repeat(4000),
        bracketsWithNoDestination: '[a]('.repeat(2000),
        backticks: '`'.repeat(8000),
        // pairs into 2,000 code spans of a space each
        backticksSpaced: '` '.repeat(4000),
        backtickRunsOfEveryLength: Array.from({ length: 120 }, (_, i) => `${'`'.repeat(i + 1)}x`).join(''),
        stars: '*a '.repeat(2666),
        underscores: '_a '.repeat(2666),
        refusedLinks: '[a](javascript:x)'.repeat(470)
    };

    it('reads each kind as the text typed (but the spaced backticks, which are code spans)', () => {
        for (const [name, text] of Object.entries(inputs).filter(([key]) => key !== 'backticksSpaced')) {
            expect(parse(text).flatMap((block) => block.children), name).toEqual([text]);
        }
        expect(parse(inputs.backticksSpaced)[0].children.filter((node) => node.type === 'code')).toHaveLength(2000);
    });

    it('reads all of them, at the 8,000-character limit, well inside a generous bound', () => {
        const started = performance.now();
        for (const text of Object.values(inputs)) {
            parse(text);
        }
        expect(performance.now() - started).toBeLessThan(3000);
    });
});

describe('code', () => {
    it('reads `code` as code, whose content is not read further', () => {
        expect(inline('run `npm *test*` now')).toEqual(['run ', { type: 'code', text: 'npm *test*' }, ' now']);
    });

    it('closes a span only with a run of as many backticks, and leaves an unmatched run as typed', () => {
        expect(inline('a ` b `` c')).toEqual(['a ` b `` c']);
        expect(inline('``a ` b`` c')).toEqual([{ type: 'code', text: 'a ` b' }, ' c']);
    });
});

describe('links', () => {
    it('keeps http: and https: destinations and Skyve record links', () => {
        expect(inline('[docs](https://skyve.org/a?b=c)')).toEqual([{ type: 'link', href: 'https://skyve.org/a?b=c', record: null, children: ['docs'] }]);
        expect(inline('[plain](HTTP://example.com)')[0].href).toBe('HTTP://example.com');
        expect(inline('[week](?a=e&m=time&d=Timesheet&i=ts-1)')).toEqual([{ type: 'link', href: '?a=e&m=time&d=Timesheet&i=ts-1',
            record: { module: 'time', document: 'Timesheet', bizId: 'ts-1' }, children: ['week'] }]);
    });

    it('leaves javascript:, data:, other schemes, other router links and spaced destinations as the text typed', () => {
        for (const text of ['[x](javascript:alert(1))', '[x](JavaScript:alert(1))', '[x](data:text/html,<b>x</b>)', '[x](vbscript:msgbox)',
            '[x](//evil.example)', '[x](/relative)', '[x](?a=l&m=time&q=all)', '[x](?a=e&m=time&d=Timesheet&i=ts1&x=1)',
            '[x](mailto:a@b.org)']) {
            expect(inline(text).every((node) => (typeof node === 'string') || (node.type !== 'link'))).toBe(true);
        }
        expect(inline('[x](javascript:alert(1))')).toEqual(['[x](javascript:alert(1))']);
        // obfuscated schemes: a leading space or control character, a tab or newline inside, an entity, a no-break space
        for (const text of ['[x]( javascript:alert(1))', '[x](\u0001javascript:alert(1))', '[x](java\tscript:alert(1))',
            '[x](java\nscript:alert(1))', '[x](&#106;avascript:alert(1))', '[x](\u00A0javascript:alert(1))',
            '[x](javascript&colon;alert(1))']) {
            expect(parse(text).flatMap((block) => block.children).every((node) => typeof node === 'string'), JSON.stringify(text)).toBe(true);
        }
        // a destination with a space is not one: its address is linked as a bare one
        expect(inline('[x](https://a.org b)')).toEqual(['[x](', { type: 'link', href: 'https://a.org', record: null, children: ['https://a.org'] }, ' b)']);
    });

    it('links a bare http: or https: address, leaving the punctuation after it', () => {
        expect(inline('see https://example.com/a_b?c=d. Then http://x.org!')).toEqual(['see ',
            { type: 'link', href: 'https://example.com/a_b?c=d', record: null, children: ['https://example.com/a_b?c=d'] }, '. Then ',
            { type: 'link', href: 'http://x.org', record: null, children: ['http://x.org'] }, '!']);
        expect(inline('xhttps://example.com')).toEqual(['xhttps://example.com']);
    });

    it('reads emphasis inside a link, and no link inside a link', () => {
        expect(inline('[**bold** https://b.org](https://a.org)')).toEqual([{ type: 'link', href: 'https://a.org', record: null,
            children: [{ type: 'strong', children: ['bold'] }, ' https://b.org'] }]);
    });
});

describe('blocks', () => {
    it('reads bulleted and numbered lists, keeping the paragraphs between them with their line breaks', () => {
        expect(parse('Intro\nsecond line\n- one\n* two\n+ three\n\n1. first\n2) second\nAfter')).toEqual([
            { type: 'paragraph', children: ['Intro\nsecond line'] },
            { type: 'list', ordered: false, children: [['one'], ['two'], ['three']] },
            { type: 'list', ordered: true, children: [['first'], ['second']] },
            { type: 'paragraph', children: ['After'] }
        ]);
    });

    it('keeps a line that starts with emphasis as a paragraph, and reads nothing for blank text', () => {
        expect(parse('*not a list*')).toEqual([{ type: 'paragraph', children: [{ type: 'em', children: ['not a list'] }] }]);
        expect(parse('')).toEqual([]);
        expect(parse('\n  \n')).toEqual([]);
    });
});

describe('rendering', () => {
    it('shows a script, a bare tag and character references as typed, never as elements', () => {
        const element = render('<script>alert("x")</script> <img src=x onerror="alert(1)"> <b>tag</b> &lt;b&gt; &amp;');
        expect(element.querySelector('script, img, b')).toBeNull();
        expect(element.textContent).toBe('<script>alert("x")</script> <img src=x onerror="alert(1)"> <b>tag</b> &lt;b&gt; &amp;');
    });

    it('renders emphasis, code, lists and links as their elements, with the text inside as text', () => {
        const element = render('**bold *<i>it</i>*** `<b>x</b>`\n- [a <b>](https://a.org/?q=<x>)\n1. two');
        expect(element.querySelector('strong > em').textContent).toBe('<i>it</i>');
        expect(element.querySelector('code').textContent).toBe('<b>x</b>');
        const link = element.querySelector('ul > li > a');
        expect(link.textContent).toBe('a <b>');
        expect(link.getAttribute('href')).toBe('https://a.org/?q=<x>');
        expect(link.getAttribute('target')).toBe('_blank');
        expect(link.getAttribute('rel')).toBe('noopener noreferrer nofollow');
        expect(element.querySelector('ol > li').textContent).toBe('two');
        expect(element.querySelector('b, i')).toBeNull();
    });

    it('renders a javascript: link as its text, with no link at all', () => {
        const element = render('[click](javascript:alert(document.cookie))');
        expect(element.querySelector('a')).toBeNull();
        expect(element.textContent).toBe('[click](javascript:alert(document.cookie))');
    });

    it('opens a record link through the cancellable skyve-cockpit-open-record event, leaving modified clicks to the browser', () => {
        const element = render('[the week](?a=e&m=time&d=Timesheet&i=ts1)');
        const link = element.querySelector('a');
        expect(link.getAttribute('href')).toBe('/?a=e&m=time&d=Timesheet&i=ts1');
        expect(link.hasAttribute('target')).toBe(false);
        const opened = vi.fn((event) => event.preventDefault());
        window.addEventListener('skyve-cockpit-open-record', opened);
        link.dispatchEvent(new MouseEvent('click', { bubbles: true, cancelable: true, button: 0, ctrlKey: true }));
        expect(opened).not.toHaveBeenCalled();
        const click = new MouseEvent('click', { bubbles: true, cancelable: true, button: 0 });
        link.dispatchEvent(click);
        window.removeEventListener('skyve-cockpit-open-record', opened);
        expect(click.defaultPrevented).toBe(true);
        expect(opened).toHaveBeenCalledTimes(1);
        expect(opened.mock.calls[0][0].detail).toEqual({ module: 'time', document: 'Timesheet', bizId: 'ts1' });
    });
});
