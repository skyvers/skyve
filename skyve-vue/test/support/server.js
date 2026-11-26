// What a stubbed fetch answers in the cockpit's tests: CockpitServlet's JSON answers, and answers held back until a
// test lets them go. Not a test file itself (Vitest collects *.test.js only).

/**
 * An answer: a status, a body (an object is sent as JSON, a string as it is, undefined as none) and the session's
 * CSRF token in X-CSRF-TOKEN, if one is given.
 */
export function answer(status, body, token = null) {
    const headers = new Headers({ 'Content-Type': 'application/json' });
    if (token) {
        headers.set('X-CSRF-TOKEN', token);
    }
    const text = (typeof body === 'string') ? body : JSON.stringify(body);
    return new Response((body === undefined) ? null : text, { status, headers });
}

/** An answer held until release() is called: {promise, release}. */
export function held(response) {
    const { promise, resolve } = Promise.withResolvers();
    return { promise, release: () => resolve(response) };
}
