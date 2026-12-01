import { t } from './state.js';

/**
 * Whether the user can open a link's target in no UX/UI (the server's access of it): it is shown as text, with why.
 */
export function isNowhere(link) {
	return link?.access === 'nowhere';
}

/**
 * What a row says about a link that the UX/UI in use does not open: that the user has no access to it, or that it may
 * not be available here (the link stays, as a UX/UI can be chosen by the URL, and the page decides); null for a link
 * that opens here, or none.
 */
export function accessNote(link) {
	if (isNowhere(link)) {
		return t('cockpit.link.nowhere');
	}
	return (link?.access === 'elsewhere') ? t('cockpit.link.elsewhere') : null;
}
