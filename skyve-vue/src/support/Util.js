
/**
 * Create an edit url for the given module/doc/bizId. Omit bizId
 * to get a url for creating a new document.
 * 
 * @param {*} param0 
 * @returns 
 */
function createEditUrl({ module, document, bizId = '', params = null }) {

    let url = `./?a=e&m=${module}&d=${document}`;
    if ((bizId ?? '').length > 0) {
        url += `&i=${bizId}`;
    }
    for (const [name, value] of Object.entries(params ?? {})) {
        url += `&${encodeURIComponent(name)}=${encodeURIComponent(value)}`;
    }

    return url;
}

export const SNAP_KEY_PREFIX = 'dt-selected-snap-bizId-';

/**
 * Open an edit view for the request document in this window.
 * 
 * @param {Object} obj Parameter object containing: module, document, bizId and
 * optional params (request parameters to populate a new document)
 */
export function openDocInSameWindow({ module, document, bizId, params }) {

    const url = createEditUrl({ module, document, bizId, params });

    if (!!SKYVE && SKYVE?.PF?.pushHistory) {
        SKYVE.PF.pushHistory(url)
    } else {
        console.warn('openDocInNewWindow(): SKYVE.PF.pushHistory not available', url);
    }
}

/**
 * Open a new window with an edit view for the request document.
 * 
 * @param {Object} obj Parameter object containing: module, document and bizId
 */
export function openDocInNewWindow({ module, document, bizId }) {

    const url = createEditUrl({ module, document, bizId });
    window.open(url, '_blank');
}

/**
 * Convert back from a SmartClient sanitised binding to something 
 * we can send to the content/resource servlet.
 * 
 * Adapted from BindUtil.
 * 
 * @param {String} binding The SC binding
 * @returns {String} The original, unsanitised, binding
 */
export function unsanitiseBinding(binding = '') {
    // _n_ is [n] and any other _ is ., in one pass from the left. Not replaceAll: SmartClient patches
    // String.prototype.replaceAll to split and join, which takes a pattern's $1 or a function literally.
    return binding.replace(/_(\d*)_|_/g, (match, index) => ((index === undefined) ? '.' : `[${index}]`));
}