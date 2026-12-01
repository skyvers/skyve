import { state, t, userErrorShown } from './state.js';
import { ServerError } from './server.js';

/**
 * Counts background fetches started and failed, so that a success clears only a background error from before it
 * began.
 */
let sequence = 0;
/** The sequence number when the background error shown was set (a user action's needs none: nothing clears it). */
let failedAt = 0;

/**
 * The message for a failure: a ServerError's own; for anything else (the panel's own failure, such as an answer of the
 * wrong shape) a general message, with the detail in the console.
 */
export function messageOf(error) {
	if (error instanceof ServerError) {
		return error.message;
	}
	console.error('SKYVE.cockpit', error);
	return t('cockpit.error.unexpected');
}

/**
 * Runs one of the user's actions against the server and shows its failure, by the rule at state.error: it clears the
 * message shown as it starts, and its own failure stays until the user dismisses it or acts again.
 * Resolves true on success. Used by every tab's user actions.
 */
export async function attemptByUser(operation) {
	state.error = null;
	try {
		await operation();
		return true;
	}
	catch (error) {
		state.error = messageOf(error);
		state.errorByUser = true;
		return false;
	}
}

/**
 * Runs a background fetch against the server, by the rule at state.error: its success clears a background failure
 * from before it began (not one from a fetch that failed while it ran: counts and lists are fetched together and one
 * may fail alone), and its failure is shown unless a user action's message is. Resolves true on success. Used by every
 * tab's background fetches.
 */
export async function attemptInBackground(operation) {
	const started = ++sequence;
	try {
		await operation();
		if (!userErrorShown() && (failedAt < started)) {
			state.error = null;
		}
		return true;
	}
	catch (error) {
		const message = messageOf(error);
		if (!userErrorShown()) {
			failedAt = ++sequence;
			state.error = message;
			state.errorByUser = false;
		}
		return false;
	}
}

/**
 * A queue that runs its tasks one at a time, in the order given, whether or not earlier ones failed.
 * Returns the function that adds a task and resolves with its result.
 */
export function serial() {
	let tail = Promise.resolve();
	return (task) => {
		const run = tail.then(task);
		tail = run.catch(() => undefined);
		return run;
	};
}

/**
 * A refresh on a serial queue that is queued at most once: calls made before it starts share it, and calls made while
 * it runs queue it once more, so the last state the server reports is the one shown.
 */
export function refresh(enqueue, task) {
	let queued = null;
	return () => {
		queued ??= enqueue(() => {
			queued = null;
			return task();
		});
		return queued;
	};
}
