/**
 * The dev page's host: the stand-in server, the queueing stub that skyve-web's common/util.js provides on real pages,
 * calls made before the entry loads (to show the queue replayed), and the page's controls. Dev page only.
 * ?nostub loads the entry with no stub; ?pre=open or ?pre=close calls that before mount(); ?theme=<name> and &dark
 * set editorial's variables; ?ties seeds equal created times (see standin.js); ?t=<thread id> opens the panel on a
 * thread, as the digest's links do. The browser checks that drive this page are kept by the cockpit build, outside
 * this repository.
 */
import './standin.js';
import { ENGLISH } from './strings.js';

const params = new URLSearchParams(window.location.search);
const $ = (id) => document.getElementById(id);

/** Logs a line on the page (the browser checks read it too). */
function log(line) {
	$('dev-log').textContent += `${line}\n`;
}

window.addEventListener('skyve-cockpit-layout', (event) => log(`layout ${JSON.stringify(event.detail)}`));
window.addEventListener('skyve-cockpit-open-record', (event) => {
	log(`open-record ${JSON.stringify(event.detail)}`);
	if ($('dev-host-records').checked) {
		event.preventDefault();
	}
});
window.addEventListener('skyve-cockpit-open-list', (event) => {
	log(`open-list ${JSON.stringify(event.detail)}`);
	if ($('dev-host-lists').checked) {
		event.preventDefault();
	}
});

/** The contract's stub, as common/util.js defines it: each method queues [methodName, argumentsArray]. */
function stub() {
	window.SKYVE ??= {};
	if (!window.SKYVE.cockpit) {
		const queue = [];
		const cockpit = { queue };
		for (const name of ['mount', 'attachButton', 'context', 'changed', 'open', 'close']) {
			cockpit[name] = (...args) => queue.push([name, args]);
		}
		window.SKYVE.cockpit = cockpit;
	}
}

/** The texts a page gives the panel itself: those needed before it has loaded, or without it. */
const INLINE = ['cockpit.title', 'cockpit.close', 'cockpit.button', 'cockpit.button.unread', 'cockpit.loading', 'cockpit.error.load',
	'cockpit.error.network', 'cockpit.error.server', 'cockpit.error.unexpected'];

/** What the host page does once its frame is drawn: mount the panel, attach the button, record the view. */
function host() {
	window.SKYVE.cockpit.mount($('dev-cockpit'), {
		strings: Object.fromEntries(INLINE.map((key) => [key, ENGLISH[key]])),
		stringsUrl: 'cockpit/strings?v=dev',
		user: { id: 'u1', name: 'Mike Sands' },
		renderer: 'pf'
	});
	window.SKYVE.cockpit.attachButton($('dev-cockpit-button'));
	window.SKYVE.cockpit.context({ module: 'time', document: 'Timesheet', bizId: 'ts1', bizKey: 'Week ending 22 Nov', webId: 'w1', persisted: true });
	window.SKYVE.cockpit.changed();
}

if (params.has('nostub')) {
	await import('../cockpit.js');
	host();
}
else {
	stub();
	if (params.get('pre') === 'open') {
		window.SKYVE.cockpit.open();
	}
	else if (params.get('pre') === 'close') {
		window.SKYVE.cockpit.close();
	}
	host();
	log(`queued before the entry: ${window.SKYVE.cockpit.queue.map(([name]) => name).join(', ')}`);
	await import('../cockpit.js');
}

// the same module instance as the entry's, as Vite serves it once: to show what context() recorded
const { state } = await import('./state.js');
window.cockpitDevState = state;
const showContext = () => {
	$('dev-context-shown').textContent = JSON.stringify(state.context);
};
showContext();

const push = () => window.SKYVE.cockpit.changed({ type: 'c', what: 'activity' });
$('dev-add').addEventListener('click', () => {
	window.cockpitStandIn.add();
	push();
});
$('dev-add-silent').addEventListener('click', () => window.cockpitStandIn.add());
$('dev-push').addEventListener('click', push);
$('dev-reopen').addEventListener('click', () => window.SKYVE.cockpit.changed());
$('dev-read-elsewhere').addEventListener('click', () => {
	window.cockpitStandIn.readElsewhere();
	push();
});
$('dev-fail').addEventListener('click', () => {
	window.cockpitStandIn.server.failNext = true;
});
$('dev-context').addEventListener('click', () => {
	window.SKYVE.cockpit.context({ module: 'admin', document: 'Contact', bizId: 'c9', bizKey: 'Ada Lovelace', webId: 'w2', persisted: true });
	showContext();
});
$('dev-context-unsaved').addEventListener('click', () => {
	// as the hosts send a new record: it has its bizId already, and is not persisted
	window.SKYVE.cockpit.context({ module: 'admin', document: 'Contact', bizId: 'new1', bizKey: null, webId: 'w3', persisted: false });
	showContext();
});
$('dev-context-none').addEventListener('click', () => {
	window.SKYVE.cockpit.context(null);
	showContext();
});

/** The thread the panel shows, or the channel when it shows none (the stand-in's "Release planning"). */
const channel = window.cockpitStandIn.server.threads.find((thread) => thread.title === 'Release planning');
const shownThread = () => state.thread?.id ?? channel.id;
$('dev-say').addEventListener('click', () => window.cockpitStandIn.say(shownThread(), `A new message at ${new Date().toLocaleTimeString()}`));
$('dev-edit').addEventListener('click', () => window.cockpitStandIn.editLast(shownThread(), 'Edited: thanks, found it.'));
$('dev-delete').addEventListener('click', () => window.cockpitStandIn.deleteLast(shownThread()));
$('dev-mention').addEventListener('click', () => window.cockpitStandIn.notifyMessage(channel.id));
$('dev-thread-link').href = `?t=${encodeURIComponent(channel.id)}`;
$('dev-inbox-arrives').addEventListener('click', () => window.cockpitStandIn.inboxArrives());
$('dev-inbox-fail').addEventListener('click', () => window.cockpitStandIn.failProvider('Timesheets to approve'));
$('dev-inbox-remove').addEventListener('click', () => window.cockpitStandIn.removeProvider('Purchase orders'));
$('dev-inbox-add').addEventListener('click', () => window.cockpitStandIn.addInboxItems());
$('dev-inbox-blank').addEventListener('click', () => window.cockpitStandIn.blankItems());
$('dev-inbox-empty').addEventListener('click', () => window.cockpitStandIn.emptyInbox());
$('dev-inbox-reseed').addEventListener('click', () => window.cockpitStandIn.reseedInbox());
$('dev-open').addEventListener('click', () => window.SKYVE.cockpit.open());
$('dev-close').addEventListener('click', () => window.SKYVE.cockpit.close());

/** Editorial's light palette (main.css), its theme accents (themes/*.css) and its dark palette (themes/dark.css). */
const LIGHT = `
	--skyve-editorial-accent-rgb: 59, 130, 246;
	--skyve-editorial-accent: rgb(var(--skyve-editorial-accent-rgb));
	--skyve-editorial-accent-hover: #2563EB;
	--skyve-editorial-accent-soft: rgba(var(--skyve-editorial-accent-rgb), 0.10);
	--skyve-editorial-focus-ring: rgba(var(--skyve-editorial-accent-rgb), 0.28);
	--skyve-editorial-font: 'Montserrat', -apple-system, 'Segoe UI', Roboto, 'Helvetica Neue', Arial, 'Noto Sans', sans-serif;
	--skyve-editorial-menu-text: #444c56;
	--skyve-editorial-page-bg: #f8fafc;
	--skyve-editorial-panel-bg: #fff;
	--skyve-editorial-panel-border: rgba(210, 215, 217, 0.85);
	--skyve-editorial-panel-header-bg: #f3f6fb;
	--skyve-editorial-button-secondary-fg: #64748b;
	--skyve-editorial-danger: #dc2626;
	--skyve-editorial-danger-soft: rgba(220, 38, 38, 0.10);
	--skyve-editorial-info: #0284c7;
	--skyve-editorial-info-soft: rgba(2, 132, 199, 0.10);
	--skyve-editorial-success: #16a34a;
	--skyve-editorial-success-soft: rgba(22, 163, 74, 0.10);
	--skyve-editorial-warning: #d97706;
	--skyve-editorial-warning-soft: rgba(217, 119, 6, 0.12);`;
const THEMES = {
	blue: '--skyve-editorial-dark-accent-rgb: 144, 202, 249; --skyve-editorial-dark-accent-hover: #64B5F6;',
	emerald: `--skyve-editorial-accent-rgb: 16, 185, 129; --skyve-editorial-accent-hover: #059669;
		--skyve-editorial-dark-accent-rgb: 110, 231, 183; --skyve-editorial-dark-accent-hover: #34D399;`,
	indigo: `--skyve-editorial-accent-rgb: 99, 102, 241; --skyve-editorial-accent-hover: #4F46E5;
		--skyve-editorial-dark-accent-rgb: 165, 180, 252; --skyve-editorial-dark-accent-hover: #818CF8;`,
	custom: `--skyve-editorial-accent-rgb: 0, 75, 136; --skyve-editorial-accent-hover: #00447A;
		--skyve-editorial-dark-accent-rgb: 92, 164, 214; --skyve-editorial-dark-accent-hover: #3D8FC5;`
};
const DARK = `
	color-scheme: dark;
	--skyve-editorial-accent-rgb: var(--skyve-editorial-dark-accent-rgb, 144, 202, 249);
	--skyve-editorial-accent-hover: var(--skyve-editorial-dark-accent-hover, #64B5F6);
	--skyve-editorial-accent-soft: rgba(var(--skyve-editorial-accent-rgb), 0.18);
	--skyve-editorial-button-secondary-fg: #94a3b8;
	--skyve-editorial-menu-text: rgba(255, 255, 255, 0.75);
	--skyve-editorial-page-bg: #121212;
	--skyve-editorial-panel-bg: #1e1e1e;
	--skyve-editorial-panel-border: #383838;
	--skyve-editorial-panel-header-bg: #262626;`;

/** The editorial variables the theme switch sets (none: the cockpit's fallbacks show). */
const themeStyle = document.createElement('style');
document.head.append(themeStyle);

/**
 * Sets editorial's variables for the chosen theme and mode, as editorial's stylesheets would (or none at all).
 */
function applyTheme() {
	const theme = $('dev-theme-select').value;
	const rules = [];
	if (theme) {
		rules.push(LIGHT, THEMES[theme]);
		if ($('dev-dark').checked) {
			rules.push(DARK);
		}
	}
	themeStyle.textContent = rules.map((rule) => `:root {${rule}}`).join('\n');
}
$('dev-theme-select').addEventListener('change', applyTheme);
$('dev-dark').addEventListener('change', applyTheme);
if (params.has('theme')) {
	$('dev-theme-select').value = params.get('theme');
	$('dev-dark').checked = params.has('dark');
}
applyTheme();
