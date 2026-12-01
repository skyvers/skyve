import { watchEffect } from 'vue';
import { state, t, wide, width } from './state.js';
import { closePanel, keySheet, PANEL_ID } from './visibility.js';

/** The panel's place while it has not loaded, {root, title, close, body} elements, or null when it is not on the page. */
let shell = null;
/** What the body shows: the loading text (false) or the alert (true), or null before either. */
let failureShown = null;

/**
 * Makes the elements: the panel's root, its header with its title and Close button, and its body. It is plain DOM, as
 * it stands in for the panel until the panel's code has loaded; Cockpit.vue's root and header are the same.
 */
function createShell() {
	const root = document.createElement('aside');
	root.id = PANEL_ID;
	root.setAttribute('aria-labelledby', 'skyve-cockpit-title');
	// no text goes into this markup: the texts are set as text, below
	root.innerHTML = '<header class="skyve-cockpit-header">' +
		'<h2 id="skyve-cockpit-title" class="skyve-cockpit-title"></h2>' +
		'<button type="button" class="skyve-cockpit-icon-button">' +
		'<svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" aria-hidden="true"><path d="M6 6l12 12M18 6L6 18" /></svg>' +
		'</button></header><div class="skyve-cockpit-body"></div>';
	root.addEventListener('keydown', keySheet);
	const close = root.querySelector('button');
	close.addEventListener('click', closePanel);
	return { root, title: root.querySelector('h2'), close, body: root.querySelector('.skyve-cockpit-body') };
}

/**
 * Shows the loading text in the body, or, when the panel could not be loaded, an alert that says so.
 */
function showBody(failed) {
	if (failed !== failureShown) {
		failureShown = failed;
		const text = document.createElement(failed ? 'span' : 'output');
		if (failed) {
			const alert = document.createElement('div');
			alert.className = 'skyve-cockpit-error';
			alert.setAttribute('role', 'alert');
			text.className = 'skyve-cockpit-error-text';
			alert.append(text);
			shell.body.replaceChildren(alert);
		}
		else {
			text.className = 'skyve-cockpit-empty';
			shell.body.replaceChildren(text);
		}
	}
	shell.body.querySelector('.skyve-cockpit-error-text, .skyve-cockpit-empty').textContent = t(failed ? 'cockpit.error.load' : 'cockpit.loading');
}

/**
 * The panel's place while it is open and has not loaded: docked, or a sheet (a modal dialog, which takes focus as it
 * appears), as the panel is, with its header and Close button, and the loading text or the alert. It goes when the
 * panel closes or has loaded.
 */
watchEffect(() => {
	if (!state.element || !state.open || state.loaded) {
		shell?.root.remove();
		shell = null;
		failureShown = null;
		return;
	}
	const sheet = !wide.value;
	const closeText = t('cockpit.close');
	shell ??= createShell();
	const { root, title, close } = shell;
	root.className = sheet ? 'skyve-cockpit skyve-cockpit-sheet' : 'skyve-cockpit';
	root.style.width = sheet ? '' : `${width.value}px`;
	if (sheet) {
		root.setAttribute('role', 'dialog');
		root.setAttribute('aria-modal', 'true');
	}
	else {
		root.removeAttribute('role');
		root.removeAttribute('aria-modal');
	}
	title.textContent = t('cockpit.title');
	close.setAttribute('aria-label', closeText);
	close.setAttribute('title', closeText);
	showBody(state.loadFailed);
	// a sheet takes focus, and a move would drop the focus a docked one has
	const focused = sheet || root.contains(document.activeElement);
	if (root.parentNode !== state.element) {
		state.element.replaceChildren(root);
	}
	if (focused && !root.contains(document.activeElement)) {
		close.focus();
	}
});
