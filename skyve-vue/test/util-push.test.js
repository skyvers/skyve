// SKYVE.connectPush in skyve-web's common/util.js: the page's push stream, reopened when the browser has ended it for
// good. util.js runs in a jsdom window (as in util-stubs.test.js) with a stand-in EventSource and fetch, Vitest's fake
// timers and a Math.random of the test's.
import { readFileSync } from 'node:fs';
import { JSDOM } from 'jsdom';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

const UTIL = readFileSync(new URL('../../skyve-web/src/js/common/util.js', import.meta.url), 'utf8');
const CONNECTING = 0;
const OPEN = 1;
const CLOSED = 2;
/** What Math.random answers unless a test says otherwise: each wait is then its middle value, 10 s, 20 s and so on. */
const MIDDLE = 0.5;

/** Each EventSource made, in order. */
let streams;
/** Each question asked, in order: { url, options, answer(status), answerOpaqueRedirect(), fail() }. */
let questions;
/** The page's timers that are waiting (jsdom has its own). */
let timers;
let random;
let visibility;
let focused;
let window;
let onMessage;
let onOpen;

/** An EventSource whose life the test drives. */
class StreamStandIn {
    static CONNECTING = CONNECTING;
    static OPEN = OPEN;
    static CLOSED = CLOSED;

    constructor(url) {
        this.url = url;
        this.readyState = CONNECTING;
        streams.push(this);
        expect(streams.filter((stream) => stream.readyState !== CLOSED), 'one stream at a time').toHaveLength(1);
    }

    close() {
        this.readyState = CLOSED;
    }

    /** The server opens it. */
    opens() {
        this.readyState = OPEN;
        this.onopen();
    }

    /** It is dropped, or cannot be reached: the browser reopens it. */
    drops() {
        this.readyState = CONNECTING;
        this.onerror();
    }

    /** It is answered with an error or something that is not a stream: the browser ends it for good. */
    ends() {
        this.readyState = CLOSED;
        this.onerror();
    }
}

/** A fetch that the test answers, and that rejects when it is aborted, as the browser's does. */
function fetchStandIn(url, options) {
    return new Promise((resolve, reject) => {
        options.signal.addEventListener('abort', () => reject(new Error('aborted')));
        const response = (status, type) => resolve({ status, type, ok: (status >= 200) && (status < 300) });
        questions.push({
            url,
            options,
            answer: (status) => response(status, 'basic'),
            answerOpaqueRedirect: () => response(0, 'opaqueredirect'),
            fail: () => reject(new TypeError('Failed to fetch'))
        });
    });
}

/** Lets the promises that are ready run. */
const settle = () => vi.advanceTimersByTimeAsync(0);
const advance = (milliseconds) => vi.advanceTimersByTimeAsync(milliseconds);
const lastStream = () => streams[streams.length - 1];
const lastQuestion = () => questions[questions.length - 1];

/** Asserts that the next question is asked after exactly this wait. */
async function expectQuestionAfter(milliseconds) {
    const asked = questions.length;
    await advance(milliseconds - 1);
    expect(questions, `nothing is asked before ${milliseconds} ms`).toHaveLength(asked);
    await advance(1);
    expect(questions, `it is asked at ${milliseconds} ms`).toHaveLength(asked + 1);
}

/** Asserts that the page does nothing more, however long it stays. */
async function expectLeftClosed() {
    const made = streams.length;
    const asked = questions.length;
    await advance(24 * 60 * 60 * 1000);
    expect(streams, 'no more streams').toHaveLength(made);
    expect(questions, 'no more questions').toHaveLength(asked);
    expect(lastStream().readyState).toBe(CLOSED);
    expect(timers.size, 'nothing is waiting').toBe(0);
}

/** Dispatches an event, on the window unless told otherwise, whose listeners must not throw. */
function dispatch(type, values, target = window) {
    const failed = vi.fn();
    window.addEventListener('error', failed);
    target.dispatchEvent(Object.assign(new window.Event(type), values));
    expect(failed, `${type} throws nothing`).not.toHaveBeenCalled();
}

const leave = () => dispatch('pagehide', { persisted: true });
const restore = () => dispatch('pageshow', { persisted: true });

/** The window loses the focus to another window, or to an iframe of the page. */
function blur(to) {
    focused = (to === 'iframe');
    dispatch('blur');
}

/** The window is focused after another was. */
function focus() {
    blur('window');
    focused = true;
    dispatch('focus');
}

/** The page becomes visible, or hidden. */
function become(state) {
    visibility = state;
    dispatch('visibilitychange', {}, window.document);
}

/** The ways the user comes back to the page. */
const RETURNS = [['it becomes visible', () => become('visible')], ['its window is focused', focus]];

/** Ends the stream for good and answers its question so that it is left closed, and the gap between returns is over. */
async function giveUp() {
    lastStream().ends();
    await advance(10000);
    lastQuestion().answer(403);
    await expectLeftClosed();
}

/** Asserts that one stream is open or opening, and that nothing but it is at work. */
async function expectOneStream(made) {
    expect(streams).toHaveLength(made);
    expect(streams.filter((stream) => stream.readyState !== CLOSED)).toEqual([lastStream()]);
    const asked = questions.length;
    await advance(24 * 60 * 60 * 1000);
    expect(streams).toHaveLength(made);
    expect(questions).toHaveLength(asked);
}

/** Loads util.js into a new page and connects it. */
function connect() {
    streams = [];
    questions = [];
    random = MIDDLE;
    visibility = 'visible';
    focused = true;
    onMessage = vi.fn();
    onOpen = vi.fn();
    ({ window } = new JSDOM('<!doctype html><html><head></head><body></body></html>',
                            { url: 'http://localhost/skyve/', runScripts: 'outside-only' }));
    timers = new Set();
    window.setTimeout = (callback, wait) => {
        const timer = setTimeout(() => {
            timers.delete(timer);
            callback();
        }, wait);
        timers.add(timer);
        return timer;
    };
    window.clearTimeout = (timer) => {
        timers.delete(timer);
        clearTimeout(timer);
    };
    window.EventSource = StreamStandIn;
    window.fetch = fetchStandIn;
    window.Math.random = () => random;
    window.performance.now = () => performance.now();
    Object.defineProperty(window.document, 'visibilityState', { get: () => visibility });
    window.document.hasFocus = () => focused;
    window.eval(UTIL);
    window.SKYVE.connectPush(onMessage, onOpen);
}

beforeEach(() => {
    vi.useFakeTimers();
    connect();
});

afterEach(() => {
    vi.useRealTimers();
});

describe('the stream', () => {
    it('is opened at once, on the stream\'s address', () => {
        expect(streams.map((stream) => stream.url)).toEqual(['sse/stream']);
    });

    it('gives each push\'s items to onMessage', () => {
        lastStream().opens();
        lastStream().onmessage({ data: '[]' });
        lastStream().onmessage({ data: '[{"type":"c","what":"inbox","spread":10}]' });
        expect(onMessage.mock.calls).toEqual([[[]], [[{ type: 'c', what: 'inbox', spread: 10 }]]]);
    });

    it('calls onOpen, with no arguments, each time it opens and at no other time', async () => {
        expect(onOpen).not.toHaveBeenCalled();
        lastStream().opens();
        expect(onOpen.mock.calls).toEqual([[]]);
        lastStream().drops();
        expect(onOpen).toHaveBeenCalledTimes(1);
        lastStream().opens();
        expect(onOpen).toHaveBeenCalledTimes(2);
        lastStream().ends();
        await advance(10000);
        lastQuestion().answer(200);
        await settle();
        expect(onOpen, 'allowed, not open yet').toHaveBeenCalledTimes(2);
        lastStream().opens();
        expect(onOpen.mock.calls).toEqual([[], [], []]);
    });

    it('needs no onOpen', () => {
        window.SKYVE.connectPush = null;
        streams[0].close();
        window.eval(UTIL);
        window.SKYVE.connectPush(onMessage);
        lastStream().opens();
        lastStream().onmessage({ data: '[]' });
        expect(onMessage).toHaveBeenCalledTimes(1);
    });

    it('is left to the browser when it is dropped', async () => {
        lastStream().opens();
        lastStream().drops();
        await advance(24 * 60 * 60 * 1000);
        lastStream().drops();
        await advance(24 * 60 * 60 * 1000);
        expect(questions).toEqual([]);
        expect(streams).toHaveLength(1);
        expect(lastStream().readyState).toBe(CONNECTING);
    });
});

describe('a stream ended for good', () => {
    it('is asked for with OPTIONS, as a stream, without following a redirect', async () => {
        lastStream().opens();
        lastStream().ends();
        await expectQuestionAfter(10000);
        const { url, options } = lastQuestion();
        expect(url).toBe('sse/stream');
        expect(options.method).toBe('OPTIONS');
        expect(options.headers).toEqual({ Accept: 'text/event-stream' });
        expect(options.redirect).toBe('manual');
    });

    it('is opened again, once, when the answer allows it, and gives its pushes', async () => {
        lastStream().opens();
        lastStream().ends();
        await advance(10000);
        expect(streams, 'not before the answer').toHaveLength(1);
        lastQuestion().answer(200);
        await settle();
        expect(streams).toHaveLength(2);
        lastStream().opens();
        lastStream().onmessage({ data: '[{"type":"r"}]' });
        expect(onMessage.mock.calls).toEqual([[[{ type: 'r' }]]]);
        await advance(24 * 60 * 60 * 1000);
        expect(questions, 'nothing is waiting for an answer').toHaveLength(1);
        expect(streams).toHaveLength(2);
    });

    it('is asked for when it never opened', async () => {
        lastStream().ends();
        await expectQuestionAfter(10000);
    });

    it.each([404, 502, 503, 504])('is asked for again when the answer is %i, for as long as it is', async (status) => {
        lastStream().ends();
        for (const wait of [10000, 20000, 40000, 80000, 120000, 120000, 120000]) {
            await expectQuestionAfter(wait);
            lastQuestion().answer(status);
            await settle();
        }
        await expectQuestionAfter(120000);
        lastQuestion().answer(200);
        await settle();
        expect(streams).toHaveLength(2);
    });

    it('is asked for again when there is no server to answer', async () => {
        lastStream().ends();
        for (const wait of [10000, 20000, 40000]) {
            await expectQuestionAfter(wait);
            lastQuestion().fail();
            await settle();
        }
        await advance(80000);
        lastQuestion().answer(200);
        await settle();
        expect(streams).toHaveLength(2);
    });

    it.each([400, 401, 403, 405, 406, 429, 500, 501, 505])('is left closed when the answer is %i', async (status) => {
        lastStream().ends();
        await advance(10000);
        lastQuestion().answer(status);
        await expectLeftClosed();
        expect(streams).toHaveLength(1);
    });

    it('is left closed when the answer is a redirect', async () => {
        lastStream().ends();
        await advance(10000);
        lastQuestion().answerOpaqueRedirect();
        await expectLeftClosed();
        expect(streams).toHaveLength(1);
    });
});

describe('an answer that does not come', () => {
    it('within 30 seconds is no answer: the question is dropped and asked again after the next wait', async () => {
        lastStream().ends();
        await advance(10000);
        await advance(29999);
        expect(lastQuestion().options.signal.aborted).toBe(false);
        await advance(1);
        expect(lastQuestion().options.signal.aborted).toBe(true);
        await expectQuestionAfter(20000);
        expect(questions).toHaveLength(2);
        lastQuestion().answer(200);
        await settle();
        expect(streams).toHaveLength(2);
    });

    it('is not waited for once there is one', async () => {
        lastStream().ends();
        await advance(10000);
        await advance(29999);
        lastQuestion().answer(200);
        await settle();
        lastStream().opens();
        await advance(24 * 60 * 60 * 1000);
        expect(questions).toHaveLength(1);
        expect(streams).toHaveLength(2);
    });

    it('is not waited for once the server is known to be down: one question at a time', async () => {
        lastStream().ends();
        await advance(10000);
        await advance(29999);
        lastQuestion().answer(502);
        await settle();
        await expectQuestionAfter(20000);
        expect(questions).toHaveLength(2);
    });
});

describe('a stream that is allowed but ends without opening', () => {
    /** Answers the question that comes after this wait with 200, and ends the stream it opens. */
    async function allowThenEnd(wait) {
        const made = streams.length;
        await expectQuestionAfter(wait);
        lastQuestion().answer(200);
        await settle();
        expect(streams).toHaveLength(made + 1);
        lastStream().ends();
    }

    it('is asked for again after the next wait, three times, and then left closed', async () => {
        lastStream().opens();
        lastStream().ends();
        for (const wait of [10000, 20000, 40000, 80000]) {
            await allowThenEnd(wait);
        }
        await expectLeftClosed();
        expect(questions, 'the first, and three more').toHaveLength(4);
        expect(onOpen).toHaveBeenCalledTimes(1);
    });

    it('is opened by any of them', async () => {
        lastStream().ends();
        for (const wait of [10000, 20000, 40000]) {
            await allowThenEnd(wait);
        }
        await advance(80000);
        lastQuestion().answer(200);
        await settle();
        lastStream().opens();
        expect(onOpen).toHaveBeenCalledTimes(1);
    });

    it('has three more again once it has opened, and its waits start again', async () => {
        lastStream().ends();
        for (const wait of [10000, 20000, 40000]) {
            await allowThenEnd(wait);
        }
        await advance(80000);
        lastQuestion().answer(200);
        await settle();
        lastStream().opens();
        lastStream().ends();
        for (const wait of [10000, 20000, 40000, 80000]) {
            await allowThenEnd(wait);
        }
        await expectLeftClosed();
        expect(questions).toHaveLength(8);
    });

    it('is counted through the browser\'s own tries and a server that goes down in between', async () => {
        lastStream().ends();
        await allowThenEnd(10000);
        await expectQuestionAfter(20000);
        lastQuestion().answer(502);
        await settle();
        await expectQuestionAfter(40000);
        lastQuestion().answer(200);
        await settle();
        lastStream().drops();
        lastStream().ends();
        await allowThenEnd(80000);
        await allowThenEnd(120000);
        await expectLeftClosed();
    });
});

describe('the waits', () => {
    it('are from half to one and a half times 10 s, doubling to 2 minutes', async () => {
        random = 0;
        lastStream().ends();
        for (const wait of [5000, 10000, 20000, 40000, 60000, 60000]) {
            await expectQuestionAfter(wait);
            lastQuestion().answer(503);
            await settle();
        }
        await advance(60000);
        lastQuestion().answer(200);
        await settle();
        lastStream().opens();

        random = 0.9999;
        lastStream().ends();
        for (const wait of [14999, 29998, 59996, 119992, 179988, 179988]) {
            await expectQuestionAfter(wait);
            lastQuestion().answer(503);
            await settle();
        }
    });

    it('are picked anew for each question', async () => {
        lastStream().ends();
        random = 0;
        await expectQuestionAfter(10000);
        lastQuestion().answer(503);
        await settle();
        random = 0.75;
        await expectQuestionAfter(10000);
        lastQuestion().answer(503);
        await settle();
        await expectQuestionAfter(50000);
    });
});

describe('leaving the page', () => {
    it('closes an open stream', async () => {
        lastStream().opens();
        leave();
        await expectLeftClosed();
    });

    it('closes a stream that the browser is reopening', async () => {
        lastStream().opens();
        lastStream().drops();
        leave();
        await expectLeftClosed();
    });

    it('stops a wait before a question', async () => {
        lastStream().ends();
        await advance(5000);
        leave();
        await expectLeftClosed();
        expect(questions).toEqual([]);
    });

    it('stops a question that is out', async () => {
        lastStream().ends();
        await advance(10000);
        leave();
        expect(lastQuestion().options.signal.aborted).toBe(true);
        await expectLeftClosed();
        expect(streams).toHaveLength(1);
    });

    it.each([200, 502])('stops a question whose answer, %i, has come but has not been read', async (status) => {
        lastStream().ends();
        await advance(10000);
        lastQuestion().answer(status);
        leave();
        await expectLeftClosed();
        expect(streams).toHaveLength(1);
    });

    it('stops a question after one that was answered', async () => {
        lastStream().ends();
        await advance(10000);
        lastQuestion().answer(503);
        await settle();
        await advance(20000);
        leave();
        expect(lastQuestion().options.signal.aborted).toBe(true);
        await expectLeftClosed();
    });

    it('closes the stream that was reopened', async () => {
        lastStream().ends();
        await advance(10000);
        lastQuestion().answer(200);
        await settle();
        lastStream().opens();
        leave();
        await expectLeftClosed();
        expect(streams).toHaveLength(2);
    });
});

describe('a page that beforeunload is fired on, and that stays', () => {
    /** Asserts that the question after a beforeunload opens the stream again in place of the one there was. */
    async function expectReopenedAfter(milliseconds) {
        const made = streams.length;
        const before = lastStream();
        const state = before.readyState;
        await expectQuestionAfter(milliseconds);
        expect(before.readyState, 'it is kept until then').toBe(state);
        lastQuestion().answer(200);
        await settle();
        expect(before.readyState).toBe(CLOSED);
        lastStream().opens();
        await expectOneStream(made + 1);
    }

    it('keeps its stream, and opens it again after half to one and a half minutes, as the browser may have killed it', async () => {
        lastStream().opens();
        for (const [value, wait] of [[0, 30000], [MIDDLE, 60000], [0.9999, 89994]]) {
            random = value;
            dispatch('beforeunload');
            lastStream().onmessage({ data: '[]' });
            await expectReopenedAfter(wait);
        }
        expect(onMessage).toHaveBeenCalledTimes(3);
        expect(onOpen).toHaveBeenCalledTimes(4);
    });

    it('does so once, after the last of several', async () => {
        lastStream().opens();
        dispatch('beforeunload');
        await advance(59000);
        dispatch('beforeunload');
        await advance(59000);
        dispatch('beforeunload');
        await expectReopenedAfter(60000);
        expect(questions).toHaveLength(1);
    });

    it('does so when the browser ends the stream for good, at once or later, and not before', async () => {
        for (const later of [0, 59000]) {
            lastStream().opens();
            dispatch('beforeunload');
            await advance(later);
            lastStream().ends();
            await expectReopenedAfter(60000 - later);
        }
    });

    it('does so when the browser ends the stream for good while the question is out', async () => {
        lastStream().opens();
        dispatch('beforeunload');
        await expectQuestionAfter(60000);
        lastStream().ends();
        lastQuestion().answer(200);
        await settle();
        lastStream().opens();
        await expectOneStream(2);
        expect(questions).toHaveLength(1);
    });

    it('does so when the browser is reopening the stream', async () => {
        lastStream().opens();
        dispatch('beforeunload');
        lastStream().drops();
        await expectReopenedAfter(60000);
    });

    it('puts off a wait that was going on, whose next ones then go on growing', async () => {
        lastStream().ends();
        await advance(9999);
        dispatch('beforeunload');
        await expectQuestionAfter(60000);
        lastQuestion().answer(503);
        await settle();
        await expectQuestionAfter(20000);
    });

    it('drops a question that was out, whatever becomes of it, and asks again', async () => {
        for (const finish of [() => lastQuestion().answer(200), () => lastQuestion().answer(502), () => lastQuestion().fail(), () => {}]) {
            const made = streams.length;
            lastStream().ends();
            await advance(10000);
            dispatch('beforeunload');
            expect(lastQuestion().options.signal.aborted).toBe(true);
            finish();
            await settle();
            expect(streams).toHaveLength(made);
            await expectReopenedAfter(60000);
        }
    });

    it('asks again when the server is down then, and keeps the stream meanwhile', async () => {
        lastStream().opens();
        dispatch('beforeunload');
        await expectQuestionAfter(60000);
        lastQuestion().answer(502);
        await settle();
        expect(lastStream().readyState).toBe(OPEN);
        await expectReopenedAfter(10000);
    });

    it('keeps the stream when it may not be opened again', async () => {
        lastStream().opens();
        dispatch('beforeunload');
        await expectQuestionAfter(60000);
        lastQuestion().answerOpaqueRedirect();
        await settle();
        await expectOneStream(1);
        lastStream().ends();
        await expectQuestionAfter(10000);
    });

    it('asks once when the stream had been left closed, and leaves it so', async () => {
        lastStream().ends();
        await advance(10000);
        lastQuestion().answer(403);
        await expectLeftClosed();
        dispatch('beforeunload');
        await expectQuestionAfter(60000);
        lastQuestion().answer(403);
        await expectLeftClosed();
        expect(questions).toHaveLength(2);
    });
});

describe('a page that beforeunload is fired on, and that goes away', () => {
    it.each(['open', 'ended by the browser', 'being reopened'])('asks nothing, its stream %s', async (state) => {
        random = 0;
        lastStream().opens();
        dispatch('beforeunload');
        if (state === 'ended by the browser') {
            lastStream().ends();
        }
        else if (state === 'being reopened') {
            lastStream().drops();
        }
        await advance(29999);
        leave();
        await expectLeftClosed();
        expect(questions).toEqual([]);
    });

    it('asks nothing once it has been restored, but for what ends then', async () => {
        lastStream().opens();
        dispatch('beforeunload');
        leave();
        restore();
        lastStream().opens();
        await expectOneStream(2);
        lastStream().ends();
        await expectQuestionAfter(10000);
    });

    it('asks nothing, restored without a pagehide', async () => {
        lastStream().opens();
        dispatch('beforeunload');
        restore();
        lastStream().opens();
        await expectOneStream(2);
    });
});

describe('the page\'s first pageshow', () => {
    it.each(['before', 'after'])('%s the stream opens, changes nothing', async (when) => {
        if (when === 'after') {
            lastStream().opens();
        }
        dispatch('pageshow', { persisted: false });
        await expectOneStream(1);
    });
});

describe('a page restored from the back-forward cache', () => {
    it('opens its stream again, gives its pushes and calls onOpen as at any opening', async () => {
        lastStream().opens();
        leave();
        restore();
        expect(onOpen, 'not before it opens').toHaveBeenCalledTimes(1);
        lastStream().opens();
        lastStream().onmessage({ data: '[{"type":"r"}]' });
        expect(onOpen.mock.calls).toEqual([[], []]);
        expect(onMessage.mock.calls).toEqual([[[{ type: 'r' }]]]);
        await expectOneStream(2);
    });

    it('opens it again each time', async () => {
        for (const made of [2, 3, 4]) {
            lastStream().opens();
            leave();
            restore();
            expect(streams).toHaveLength(made);
        }
        leave();
        await expectLeftClosed();
    });

    it('opens it again when it had been left closed', async () => {
        lastStream().ends();
        await advance(10000);
        lastQuestion().answer(403);
        await expectLeftClosed();
        leave();
        restore();
        lastStream().opens();
        await expectOneStream(2);
    });

    it('has its waits, and its three more questions, again', async () => {
        lastStream().ends();
        for (const wait of [10000, 20000, 40000]) {
            await expectQuestionAfter(wait);
            lastQuestion().answer(200);
            await settle();
            lastStream().ends();
        }
        leave();
        restore();
        lastStream().ends();
        for (const wait of [10000, 20000, 40000, 80000]) {
            await expectQuestionAfter(wait);
            lastQuestion().answer(200);
            await settle();
            lastStream().ends();
        }
        await expectLeftClosed();
    });

    it('has one stream without a pagehide before it', async () => {
        lastStream().opens();
        restore();
        lastStream().opens();
        await expectOneStream(2);
    });

    it('has one stream after two pageshows', async () => {
        lastStream().opens();
        leave();
        restore();
        restore();
        lastStream().opens();
        await expectOneStream(3);
    });

    it('has one stream after two pagehides', async () => {
        lastStream().opens();
        leave();
        leave();
        restore();
        lastStream().opens();
        await expectOneStream(2);
    });

    it('has one stream when the wait before a question was going on, with or without a pagehide', async () => {
        lastStream().ends();
        await advance(5000);
        leave();
        restore();
        lastStream().opens();
        await expectOneStream(2);
        lastStream().ends();
        await advance(5000);
        restore();
        lastStream().opens();
        await expectOneStream(3);
        expect(questions).toEqual([]);
    });

    it.each(['leaving', 'no pagehide'])('has one stream when a question was out (%s), whatever becomes of it', async (how) => {
        for (const finish of [() => lastQuestion().answer(200), () => lastQuestion().answer(502), () => lastQuestion().fail(), () => {}]) {
            const made = streams.length;
            lastStream().ends();
            await advance(10000);
            if (how === 'leaving') {
                leave();
            }
            restore();
            expect(lastQuestion().options.signal.aborted).toBe(true);
            finish();
            await settle();
            lastStream().opens();
            await expectOneStream(made + 1);
        }
    });

    it.each([200, 502])('has one stream when the answer %i had come but had not been read', async (status) => {
        lastStream().ends();
        await advance(10000);
        lastQuestion().answer(status);
        leave();
        restore();
        await settle();
        lastStream().opens();
        await expectOneStream(2);
    });
});

describe.each(RETURNS)('a page whose stream is left closed, when %s', (_, comeBack) => {
    it('asks at once, as a stream, and opens the stream when it may', async () => {
        lastStream().opens();
        await giveUp();
        comeBack();
        expect(questions).toHaveLength(2);
        expect(lastQuestion().url).toBe('sse/stream');
        expect(lastQuestion().options.method).toBe('OPTIONS');
        expect(lastQuestion().options.headers).toEqual({ Accept: 'text/event-stream' });
        expect(lastQuestion().options.redirect).toBe('manual');
        expect(streams, 'not before the answer').toHaveLength(1);
        lastQuestion().answer(200);
        await settle();
        lastStream().opens();
        lastStream().onmessage({ data: '[{"type":"r"}]' });
        expect(onOpen.mock.calls).toEqual([[], []]);
        expect(onMessage.mock.calls).toEqual([[[{ type: 'r' }]]]);
        await expectOneStream(2);
    });

    it.each([
        ['403', () => lastQuestion().answer(403)], ['a redirect', () => lastQuestion().answerOpaqueRedirect()], ['500', () => lastQuestion().answer(500)],
        ['404', () => lastQuestion().answer(404)], ['502', () => lastQuestion().answer(502)], ['503', () => lastQuestion().answer(503)], ['504', () => lastQuestion().answer(504)],
        ['no server', () => lastQuestion().fail()], ['no answer', () => advance(30000)]
    ])('leaves it closed after %s, and asks at the next return', async (__, answer) => {
        await giveUp();
        comeBack();
        await answer();
        await settle();
        await expectLeftClosed();
        expect(questions).toHaveLength(2);
        comeBack();
        expect(questions).toHaveLength(3);
        lastQuestion().answer(200);
        await settle();
        lastStream().opens();
        await expectOneStream(2);
    });

    it('drops a question that is not answered within 30 seconds', async () => {
        await giveUp();
        comeBack();
        await advance(29999);
        expect(lastQuestion().options.signal.aborted).toBe(false);
        await advance(1);
        expect(lastQuestion().options.signal.aborted).toBe(true);
    });

    it('asks once when its questions are used up, and opens the stream if it may and does', async () => {
        lastStream().ends();
        for (const wait of [10000, 20000, 40000, 80000]) {
            await advance(wait);
            lastQuestion().answer(200);
            await settle();
            lastStream().ends();
        }
        await expectLeftClosed();
        for (const asked of [5, 6]) {
            comeBack();
            lastQuestion().answer(200);
            await settle();
            expect(streams, 'it may').toHaveLength(asked + 1);
            lastStream().ends();
            await expectLeftClosed();
            expect(questions, 'one for each return').toHaveLength(asked);
        }
        comeBack();
        lastQuestion().answer(200);
        await settle();
        lastStream().opens();
        await expectOneStream(8);
        lastStream().ends();
        await expectQuestionAfter(10000);
    });

    it('has what is left of its three more questions when it gave up before', async () => {
        lastStream().ends();
        await advance(10000);
        lastQuestion().answer(200);
        await settle();
        lastStream().ends();
        await advance(20000);
        lastQuestion().answer(403);
        await expectLeftClosed();
        comeBack();
        lastQuestion().answer(200);
        await settle();
        lastStream().ends();
        for (const wait of [40000, 80000]) {
            await expectQuestionAfter(wait);
            lastQuestion().answer(200);
            await settle();
            lastStream().ends();
        }
        await expectLeftClosed();
    });

    it('has its waits from the first again when the stream has been open', async () => {
        await giveUp();
        comeBack();
        lastQuestion().answer(200);
        await settle();
        lastStream().opens();
        lastStream().ends();
        await expectQuestionAfter(10000);
    });

    it('asks at once for the first return, however new the page is', async () => {
        random = 0;
        lastStream().ends();
        await advance(5000);
        lastQuestion().answer(403);
        await settle();
        comeBack();
        expect(questions).toHaveLength(2);
    });

    it('asks at once for a return 10 seconds after the question for the last one', async () => {
        await giveUp();
        comeBack();
        lastQuestion().answer(403);
        await settle();
        await advance(10000);
        comeBack();
        expect(questions).toHaveLength(3);
    });

    it('asks for a sooner return when the 10 seconds are over, and once for more than one', async () => {
        await giveUp();
        comeBack();
        lastQuestion().answer(403);
        await settle();
        await advance(4000);
        comeBack();
        await advance(3000);
        become('visible');
        focus();
        await advance(2999);
        expect(questions, 'before 10 seconds').toHaveLength(2);
        await advance(1);
        expect(questions, 'at 10 seconds').toHaveLength(3);
        lastQuestion().answer(403);
        await settle();
        await advance(9999);
        comeBack();
        expect(questions, 'counted from the last question').toHaveLength(3);
        await advance(1);
        expect(questions).toHaveLength(4);
        expect(lastQuestion().options.method).toBe('OPTIONS');
        lastQuestion().answer(200);
        await settle();
        lastStream().opens();
        await expectOneStream(2);
    });

    it('asks nothing for a sooner return when the page is hidden by the time the 10 seconds are over, but asks for the next', async () => {
        await giveUp();
        comeBack();
        lastQuestion().answer(403);
        await settle();
        await advance(4000);
        comeBack();
        become('hidden');
        await expectLeftClosed();
        expect(questions).toHaveLength(2);
        become('visible');
        expect(questions).toHaveLength(3);
    });

    it('asks for a sooner return as for any: nothing after it is refused or the server is down', async () => {
        for (const status of [403, 502]) {
            await giveUp();
            comeBack();
            lastQuestion().answer(403);
            await settle();
            await advance(4000);
            comeBack();
            await advance(6000);
            lastQuestion().answer(status);
            await expectLeftClosed();
            expect(questions).toHaveLength(3);
            connect();
        }
    });

    it('does not ask for a sooner return when the page is left, or after a beforeunload asks for it then', async () => {
        await giveUp();
        comeBack();
        lastQuestion().answer(403);
        await settle();
        await advance(4000);
        comeBack();
        dispatch('beforeunload');
        await expectQuestionAfter(60000);
        lastQuestion().answer(403);
        await settle();
        comeBack();
        lastQuestion().answer(403);
        await settle();
        await advance(4000);
        comeBack();
        leave();
        await expectLeftClosed();
    });

    it('takes the events of one return, within a second, as one', async () => {
        await giveUp();
        comeBack();
        become('visible');
        focus();
        lastQuestion().answer(403);
        await settle();
        become('visible');
        focus();
        await advance(999);
        become('visible');
        focus();
        await expectLeftClosed();
        expect(questions).toHaveLength(2);
    });

    it('takes an event a second later as another return', async () => {
        await giveUp();
        comeBack();
        lastQuestion().answer(403);
        await settle();
        await advance(1000);
        comeBack();
        await expectQuestionAfter(9000);
    });

    it.each([['refused', () => lastQuestion().answer(403)], ['answered by a server that is down', () => lastQuestion().answer(502)], ['not answered', () => lastQuestion().fail()]])(
        'asks once more, 10 seconds after a question that it comes back during and that is %s', async (__, answer) => {
            await giveUp();
            comeBack();
            await advance(2000);
            become('visible');
            focus();
            await advance(1000);
            await answer();
            await settle();
            await expectQuestionAfter(7000);
            lastQuestion().answer(403);
            await expectLeftClosed();
            expect(questions).toHaveLength(3);
        });

    it('asks once more at once when the question that it comes back during is out for 10 seconds or more', async () => {
        await giveUp();
        comeBack();
        await advance(5000);
        comeBack();
        await advance(24999);
        expect(questions).toHaveLength(2);
        await advance(1);
        expect(questions, 'not answered within 30 seconds').toHaveLength(3);
        lastQuestion().answer(200);
        await settle();
        lastStream().opens();
        await expectOneStream(2);
    });

    it('asks no more when the question that it comes back during opens the stream', async () => {
        await giveUp();
        comeBack();
        await advance(2000);
        comeBack();
        lastQuestion().answer(200);
        await settle();
        expect(timers.size).toBe(0);
        lastStream().opens();
        await expectOneStream(2);
        await giveUp();
        expect(questions, 'it is not for a later question').toHaveLength(3);
    });

    it('asks no more when the page is hidden by the time the question that it comes back during is refused', async () => {
        await giveUp();
        comeBack();
        await advance(2000);
        comeBack();
        become('hidden');
        lastQuestion().answer(403);
        await expectLeftClosed();
        expect(questions).toHaveLength(2);
    });

    it('forgets that it came back during a question when the page is left, or a beforeunload drops the question', async () => {
        await giveUp();
        comeBack();
        await advance(2000);
        comeBack();
        leave();
        restore();
        await giveUp();
        expect(questions).toHaveLength(3);
        comeBack();
        await advance(2000);
        comeBack();
        dispatch('beforeunload');
        await expectQuestionAfter(60000);
        lastQuestion().answer(403);
        await expectLeftClosed();
    });

    it('asks nothing once the page has been left, until it is restored, which opens it', async () => {
        await giveUp();
        leave();
        comeBack();
        await expectLeftClosed();
        expect(questions).toHaveLength(1);
        restore();
        comeBack();
        lastStream().opens();
        await expectOneStream(2);
        expect(questions).toHaveLength(1);
        await giveUp();
        comeBack();
        expect(questions).toHaveLength(3);
    });

    it('drops its question when the page is left, whatever becomes of it', async () => {
        for (const finish of [() => lastQuestion().answer(200), () => lastQuestion().fail(), () => {}]) {
            await giveUp();
            comeBack();
            leave();
            finish();
            await expectLeftClosed();
            restore();
            lastStream().opens();
        }
    });

    it('waits for the question after a beforeunload', async () => {
        await giveUp();
        dispatch('beforeunload');
        comeBack();
        expect(questions).toHaveLength(1);
        await expectQuestionAfter(60000);
    });
});

describe.each(RETURNS)('a page whose stream is not left closed, when %s', (_, comeBack) => {
    it('asks nothing: opening, open, or being reopened by the browser', async () => {
        comeBack();
        lastStream().opens();
        await advance(10000);
        comeBack();
        lastStream().drops();
        await advance(10000);
        comeBack();
        await expectOneStream(1);
        expect(questions).toEqual([]);
    });

    it('does not ask sooner when a question is waiting, or twice when one is out', async () => {
        lastStream().ends();
        await advance(9999);
        comeBack();
        expect(questions).toEqual([]);
        await advance(1);
        expect(questions).toHaveLength(1);
        comeBack();
        expect(questions).toHaveLength(1);
        expect(lastQuestion().options.signal.aborted).toBe(false);
        lastQuestion().answer(502);
        await settle();
        comeBack();
        expect(questions).toHaveLength(1);
        await expectQuestionAfter(20000);
    });

    it('asks once more, at once, when the question it comes back during, its own, is refused', async () => {
        lastStream().ends();
        await advance(10000);
        become('visible');
        focus();
        expect(questions).toHaveLength(1);
        lastQuestion().answer(403);
        await settle();
        expect(questions).toHaveLength(2);
        lastQuestion().answer(403);
        await expectLeftClosed();
        expect(questions).toHaveLength(2);
    });

    it('asks only at the next wait when the server is down for the question it comes back during', async () => {
        lastStream().ends();
        await advance(10000);
        comeBack();
        lastQuestion().answer(502);
        await settle();
        await expectQuestionAfter(20000);
        lastQuestion().answer(403);
        await expectLeftClosed();
    });

    it('asks nothing more when it came back while a question was waiting and that is refused', async () => {
        lastStream().ends();
        await advance(5000);
        comeBack();
        await advance(5000);
        lastQuestion().answer(403);
        await expectLeftClosed();
        expect(questions).toHaveLength(1);
    });

    it('asks nothing more when it came back with the stream open and the question after a beforeunload is refused as it ends', async () => {
        lastStream().opens();
        dispatch('beforeunload');
        await advance(60000);
        comeBack();
        lastStream().ends();
        lastQuestion().answer(403);
        await expectLeftClosed();
        expect(questions).toHaveLength(1);
    });

    it('asks nothing when the question after a beforeunload is refused but the stream is open', async () => {
        lastStream().opens();
        dispatch('beforeunload');
        await advance(60000);
        lastQuestion().answer(403);
        await settle();
        comeBack();
        await expectOneStream(1);
        expect(questions).toHaveLength(1);
    });
});

describe('what is not the user coming back', () => {
    it('is the page being hidden, or focused while it is hidden', async () => {
        await giveUp();
        become('hidden');
        focus();
        await expectLeftClosed();
        expect(questions).toHaveLength(1);
    });

    it('is the focus going into and out of an iframe of the page, or coming without having gone', async () => {
        await giveUp();
        dispatch('focus');
        blur('iframe');
        dispatch('focus');
        blur('window');
        blur('iframe');
        dispatch('focus');
        await expectLeftClosed();
        expect(questions).toHaveLength(1);
    });

    it('is a second focus after one return', async () => {
        await giveUp();
        focus();
        lastQuestion().answer(403);
        await settle();
        await advance(10000);
        dispatch('focus');
        await expectLeftClosed();
        expect(questions).toHaveLength(2);
    });

    it('is a field being focused, or the window losing the focus', async () => {
        await giveUp();
        const field = window.document.createElement('input');
        window.document.body.append(field);
        field.focus();
        dispatch('focus', {}, field);
        dispatch('focusin', {}, field);
        blur('window');
        dispatch('focus', {}, field);
        await expectLeftClosed();
        expect(questions).toHaveLength(1);
    });
});

describe('whatever happens, in whatever order,', () => {
    const PAGES = 80;
    const EVENTS = 60;
    const FIRST_SEED = 20261202;
    const WAITS = [1, 500, 5000, 9999, 10000, 30000, 59000, 61000, 120000, 3600000];

    /** A repeatable Math.random (mulberry32). */
    function seeded(seed) {
        let state = seed;
        return () => {
            state = (state + 0x6D2B79F5) | 0;
            let t = Math.imul(state ^ (state >>> 15), state | 1);
            t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
            return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
        };
    }

    /** Lets the promises that are ready run, without the timers (settle() is slow for so many events). */
    async function promises() {
        for (let i = 0; i < 10; i++) {
            await null;
        }
    }

    const live = () => streams.filter((stream) => stream.readyState !== CLOSED);
    const waiting = () => questions.filter((question) => (!question.options.signal.aborted) && (!question.finished));

    /** Finishes the last question, if it is not finished, whether or not the page still waits for it. */
    function finish(how) {
        const question = lastQuestion();
        if (question && (!question.finished)) {
            question.finished = true;
            how(question);
        }
    }

    /** Asserts what must hold after every event. */
    function check(pageLeft) {
        expect(live().length, 'streams').toBeLessThanOrEqual(pageLeft ? 0 : 1);
        expect(waiting().length, 'questions out').toBeLessThanOrEqual(pageLeft ? 0 : 1);
        expect(timers.size, 'timers').toBeLessThanOrEqual(pageLeft ? 0 : 1);
    }

    /** Puts a page through random events, then lets it settle. */
    async function putThrough(pick) {
        let pageLeft = false;
        const onLive = (change) => () => live().forEach(change);
        const whileLeft = {
            wait: () => advance(pick(WAITS)),
            200: () => finish((question) => question.answer(200)),
            403: () => finish((question) => question.answer(403)),
            502: () => finish((question) => question.answer(502)),
            redirect: () => finish((question) => question.answerOpaqueRedirect()),
            fail: () => finish((question) => question.fail()),
            visible: () => become('visible'),
            focus,
            restore: () => {
                pageLeft = false;
                restore();
            }
        };
        const events = {
            ...whileLeft,
            opens: onLive((stream) => stream.readyState === CONNECTING && stream.opens()),
            drops: onLive((stream) => stream.drops()),
            ends: onLive((stream) => stream.ends()),
            beforeunload: () => dispatch('beforeunload'),
            leave: () => {
                pageLeft = true;
                leave();
            },
            hidden: () => become('hidden'),
            blurred: () => blur('window'),
            intoIframe: () => blur('iframe'),
            outOfIframe: () => dispatch('focus')
        };
        const log = [];
        try {
            for (let i = 0; i < EVENTS; i++) {
                // the events that take a page further are the likelier ones
                const name = pick([...Object.keys(pageLeft ? whileLeft : events), ...(pageLeft ? ['restore'] : ['opens', 'opens', 'wait', 'wait', 'wait', '200', '200'])]);
                log.push(name);
                await (pageLeft ? whileLeft : events)[name]();
                await promises();
                check(pageLeft);
            }
            log.push('then nothing more');
            // every question is refused from here, so that soon nothing is left to do
            const asked = questions.length;
            while (timers.size > 0) {
                await vi.advanceTimersToNextTimerAsync();
                finish((question) => question.answer(403));
                await promises();
                check(pageLeft);
                expect(questions.length, 'it stops asking').toBeLessThanOrEqual(asked + 2);
            }
            await advance(48 * 60 * 60 * 1000);
            check(pageLeft);
        }
        catch (error) {
            throw new Error(`${error.message}\nafter ${log.join(', ')}`, { cause: error });
        }
    }

    it('a page has at most one stream, one question and one timer, none of them once it is left, and it stops asking', async () => {
        for (let seed = FIRST_SEED; seed < FIRST_SEED + PAGES; seed++) {
            const next = seeded(seed);
            vi.clearAllTimers();
            connect();
            window.Math.random = next;
            try {
                await putThrough((list) => list[Math.floor(next() * list.length)]);
            }
            catch (error) {
                throw new Error(`seed ${seed}: ${error.message}`, { cause: error });
            }
        }
    });
});
