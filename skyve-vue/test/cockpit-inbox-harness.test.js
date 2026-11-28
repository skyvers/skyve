// SmartClient's desktop (skyve-web's desktop/harness.js) opens the lists and records that the cockpit links to in
// place, by cancelling the panel's skyve-cockpit-open-list and skyve-cockpit-open-record events, and leaves any link it
// does not trust or cannot place to the panel, which then loads the router URL. harness.js is a classic script run
// after SmartClient: here it runs in a jsdom window against a small stand-in for the SmartClient objects it uses.
import { readFileSync } from 'node:fs';
import { JSDOM } from 'jsdom';
import { beforeEach, describe, expect, it, vi } from 'vitest';

const HARNESS = readFileSync(new URL('../../skyve-web/src/js/desktop/harness.js', import.meta.url), 'utf8');

let window;
let isc;
let details;

/** A stand-in for SmartClient's data source class: what isc.isA.DataSource recognises, with the document it lists. */
class DataSource {
    constructor(modoc, aggregate = false) {
        this.modoc = modoc;
        this.aggregate = aggregate;
    }
}

/**
 * The admin menu's nodes, as its tree holds them: a document's list is the grid item of its default query (Contacts,
 * qContacts), beside a summary of the same document, two lists of Audit, a model's list of Contact, a map of contacts,
 * the Tags query (listed in two groups) and an edit item, some in a group.
 */
const ADMIN_MENU = [
    { name: 'qContacts', ref: 'grid', config: {} },
    { name: 'qContactsByContactType', ref: 'grid', config: {} },
    { name: 'Contact__people', ref: 'grid', config: {} },
    { name: 'qContacts_location', ref: 'map' },
    { desc: 'Audits', sub: [] },
    { name: 'qAudits', ref: 'grid', config: {} },
    { name: 'qAuditsToday', ref: 'grid', config: { autoPopulate: false } },
    { name: 'qTags', ref: 'grid', config: {} },
    { name: 'Contact', ref: 'edit' },
    { desc: 'Tagging', sub: [] },
    { name: 'qTags', ref: 'grid', config: { autoPopulate: false } }
];

/**
 * A window that has run harness.js, with the desktop's admin module in the menu (and time loaded by a view), the data
 * sources of admin's menu and one named for its Note document, and the cockpit's column made, so that its listeners
 * are on.
 */
function desktop() {
    ({ window } = new JSDOM('<!doctype html><html><body></body></html>', { url: 'http://localhost/skyve/', runScripts: 'outside-only' }));
    const listView = { contents: { name: 'list view' } };
    details = { hideMember: vi.fn(), showMember: vi.fn(), addMember: vi.fn(), hasMember: () => true };
    const canvases = { details, adminTree: { data: { root: { name: 'admin' }, getAllNodes: () => ADMIN_MENU } } };
    isc = {
        BizUtil: {
            addClassProperties(properties) {
                Object.assign(this, properties);
            },
            _modules: { time: {} },
            _currentView: { name: 'an edit view' },
            getEditView: vi.fn(),
            relinquishEditView: vi.fn()
        },
        Canvas: {
            getById: (id) => canvases[id] ?? null,
            create: () => ({ setWidth: vi.fn() })
        },
        ListView: {
            ...listView,
            setGridDataSource: vi.fn(),
            _getDataSource: (id) => window[id] ?? null
        },
        isA: { DataSource: (object) => object instanceof DataSource }
    };
    window.isc = isc;
    window.SKYVE = { cockpit: { mount: vi.fn() } };
    window.admin_qContacts = new DataSource('admin.Contact');
    window.admin_qContactsByContactType = new DataSource('admin.Contact', true);
    window.admin_Contact__people = new DataSource('admin.Contact');
    window.admin_qContacts_location = new DataSource('admin.Contact');
    window.admin_qAudits = new DataSource('admin.Audit');
    window.admin_qAuditsToday = new DataSource('admin.Audit');
    window.admin_qTags = new DataSource('admin.Tag');
    window.admin_Note = new DataSource('admin.Note');
    // a global of a data source's name that is not one
    window.admin_qFake = { not: 'a data source' };
    window.eval(HARNESS);
    isc.BizUtil.createCockpitPanel();
}

/** Dispatches the panel's cancellable event and answers whether the desktop took it (cancelled it). */
function dispatch(type, detail) {
    return !window.dispatchEvent(new window.CustomEvent(type, { cancelable: true, detail }));
}

beforeEach(desktop);

describe('the open-list event', () => {
    it.each([
        ['a document\'s list with a data source of its own name', { module: 'admin', document: 'Note', query: null }, ['admin_Note']],
        ['a document\'s list with the data source its menu item uses (its default query), as the menu does',
            { module: 'admin', document: 'Contact', query: null }, ['admin_qContacts', ADMIN_MENU[0].config]],
        ['a document\'s list whose one query the menu lists in two groups, with its first item',
            { module: 'admin', document: 'Tag', query: null }, ['admin_qTags', ADMIN_MENU[7].config]],
        ['a query\'s list', { module: 'admin', document: null, query: 'qTags' }, ['admin_qTags']]
    ])('opens %s in the desktop\'s grid, in place of the edit view, and is cancelled', (what, detail, call) => {
        const editView = isc.BizUtil._currentView;
        expect(dispatch('skyve-cockpit-open-list', detail)).toBe(true);
        expect(details.hideMember).toHaveBeenCalledWith(editView);
        expect(isc.BizUtil.relinquishEditView).toHaveBeenCalledWith(editView);
        expect(isc.BizUtil._currentView).toBe(isc.ListView.contents);
        expect(details.showMember).toHaveBeenCalledWith(isc.ListView.contents);
        expect(isc.ListView.setGridDataSource.mock.calls).toEqual([call]);
    });

    it('changes only the grid\'s data source when the list view is already shown', () => {
        isc.BizUtil._currentView = isc.ListView.contents;
        expect(dispatch('skyve-cockpit-open-list', { module: 'admin', document: null, query: 'qTags' })).toBe(true);
        expect(details.hideMember).not.toHaveBeenCalled();
        expect(details.showMember).not.toHaveBeenCalled();
        expect(isc.ListView.setGridDataSource).toHaveBeenCalledWith('admin_qTags');
    });

    it.each([
        ['a module the desktop does not know', { module: 'nowhere', document: 'Contact', query: null }],
        ['a module that is not text', { module: ['admin'], document: 'Contact', query: null }],
        ['an Object property for a module', { module: 'constructor', document: 'Contact', query: null }],
        ['a list the desktop has no data source for', { module: 'admin', document: 'User', query: null }],
        ['a document whose menu has more than one list of its rows', { module: 'admin', document: 'Audit', query: null }],
        ['a document of a module the desktop knows only from a loaded view', { module: 'time', document: 'Timesheet', query: null }],
        ['a query that has no data source, though the menu lists its document', { module: 'admin', document: null, query: 'Contact' }],
        ['a global of that name that is not a data source', { module: 'admin', document: null, query: 'qFake' }],
        ['a name that is not plain', { module: 'admin', document: null, query: 'q.Tags' }],
        ['a name that would reach another global', { module: 'admin', document: null, query: 'Contact;alert(1)' }],
        ['an Object property for a name', { module: 'admin', document: 'constructor', query: null }],
        ['__proto__ for a name', { module: 'admin', document: '__proto__', query: null }],
        ['a name starting with a digit', { module: 'admin', document: '1Contact', query: null }],
        ['no name', { module: 'admin', document: null, query: null }],
        ['no detail', null]
    ])('is left to the panel for %s: not cancelled, and the view stays', (what, detail) => {
        const view = isc.BizUtil._currentView;
        expect(dispatch('skyve-cockpit-open-list', detail)).toBe(false);
        expect(isc.ListView.setGridDataSource).not.toHaveBeenCalled();
        expect(details.hideMember).not.toHaveBeenCalled();
        expect(isc.BizUtil._currentView).toBe(view);
    });
});

describe('the open-record event (after the checks were shared with the open-list event)', () => {
    it('opens a record of a known module in the desktop, and is cancelled', () => {
        expect(dispatch('skyve-cockpit-open-record', { module: 'time', document: 'Timesheet', bizId: 'ts1' })).toBe(true);
        expect(isc.BizUtil.getEditView).toHaveBeenCalledWith('time', 'Timesheet', expect.any(Function));
    });

    it.each([
        ['an unknown module', { module: 'nowhere', document: 'Timesheet', bizId: 'ts1' }],
        ['a document that is not plain', { module: 'time', document: 'Time sheet', bizId: 'ts1' }],
        ['an Object property for a document', { module: 'time', document: 'toString', bizId: 'ts1' }],
        ['no bizId', { module: 'time', document: 'Timesheet', bizId: '' }]
    ])('is left to the panel for %s', (what, detail) => {
        expect(dispatch('skyve-cockpit-open-record', detail)).toBe(false);
        expect(isc.BizUtil.getEditView).not.toHaveBeenCalled();
    });
});
