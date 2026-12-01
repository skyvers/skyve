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
let random;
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
    expect(vi.getTimerCount(), 'nothing is waiting').toBe(0);
}

/** Dispatches a window event, whose listeners must not throw. */
function dispatch(type, values) {
    const failed = vi.fn();
    window.addEventListener('error', failed);
    window.dispatchEvent(Object.assign(new window.Event(type), values));
    expect(failed, `${type} throws nothing`).not.toHaveBeenCalled();
}

const leave = () => dispatch('pagehide', { persisted: true });
const restore = () => dispatch('pageshow', { persisted: true });

/** Asserts that one stream is open or opening, and that nothing but it is at work. */
async function expectOneStream(made) {
    expect(streams).toHaveLength(made);
    expect(streams.filter((stream) => stream.readyState !== CLOSED)).toEqual([lastStream()]);
    const asked = questions.length;
    await advance(24 * 60 * 60 * 1000);
    expect(streams).toHaveLength(made);
    expect(questions).toHaveLength(asked);
}

beforeEach(() => {
    vi.useFakeTimers();
    streams = [];
    questions = [];
    random = MIDDLE;
    onMessage = vi.fn();
    onOpen = vi.fn();
    ({ window } = new JSDOM('<!doctype html><html><head></head><body></body></html>',
                            { url: 'http://localhost/skyve/', runScripts: 'outside-only' }));
    window.setTimeout = (callback, wait) => setTimeout(callback, wait);
    window.clearTimeout = (timer) => clearTimeout(timer);
    window.EventSource = StreamStandIn;
    window.fetch = fetchStandIn;
    window.Math.random = () => random;
    window.eval(UTIL);
    window.SKYVE.connectPush(onMessage, onOpen);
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
