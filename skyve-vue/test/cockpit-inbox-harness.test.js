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
 * The admin menu's nodes, as its tree holds them: Contact's list of its default query (qContacts), beside a summary of
 * the same document and a model's list of it, Group's list of the query the server makes for it (named Group), the
 * Tags query, an edit item, and Audit's only list, a filtered query (qAuditsToday) that is not Audit's default query
 * (qAudits), in a group. The desktop no longer reads the nodes for a link: they are what an earlier menu match found.
 */
const ADMIN_MENU = [
    { name: 'qContacts', ref: 'grid', config: {} },
    { name: 'qContactsByContactType', ref: 'grid', config: {} },
    { name: 'Contact__people', ref: 'grid', config: {} },
    { name: 'Group', ref: 'grid', config: { autoPopulate: false } },
    { name: 'qTags', ref: 'grid', config: {} },
    { name: 'Contact', ref: 'edit' },
    { desc: 'Audits', sub: [] },
    { name: 'qAuditsToday', ref: 'grid', config: {} }
];

/**
 * A window that has run harness.js, with the desktop's admin module in the menu (and time loaded by a view), the data
 * sources of admin's menu, and the cockpit's column made, so that its listeners are on.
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
    window.admin_Group = new DataSource('admin.Group');
    window.admin_qTags = new DataSource('admin.Tag');
    window.admin_qAuditsToday = new DataSource('admin.Audit');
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
        ['a document\'s list with the data source of its default query, which its module names',
            { module: 'admin', document: 'Contact', query: null, defaultQuery: 'qContacts' }, ['admin_qContacts']],
        ['a document\'s list with the data source of the default query the server makes for it, named for the document',
            { module: 'admin', document: 'Group', query: null, defaultQuery: 'Group' }, ['admin_Group']],
        ['a query\'s list', { module: 'admin', document: null, query: 'qTags', defaultQuery: null }, ['admin_qTags']]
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
        expect(dispatch('skyve-cockpit-open-list', { module: 'admin', document: null, query: 'qTags', defaultQuery: null })).toBe(true);
        expect(details.hideMember).not.toHaveBeenCalled();
        expect(details.showMember).not.toHaveBeenCalled();
        expect(isc.ListView.setGridDataSource).toHaveBeenCalledWith('admin_qTags');
    });

    it.each([
        ['a module the desktop does not know', { module: 'nowhere', document: 'Contact', query: null, defaultQuery: 'qContacts' }],
        ['a module that is not text', { module: ['admin'], document: 'Contact', query: null, defaultQuery: 'qContacts' }],
        ['an Object property for a module', { module: 'constructor', document: 'Contact', query: null, defaultQuery: 'qContacts' }],
        ['a document\'s list the desktop has no data source for', { module: 'admin', document: 'User', query: null, defaultQuery: 'qUsers' }],
        ['a document whose menu lists only a filtered query of it, not its default query',
            { module: 'admin', document: 'Audit', query: null, defaultQuery: 'qAudits' }],
        ['a document\'s list with no default query, though the menu lists the document once', { module: 'admin', document: 'Contact', query: null, defaultQuery: null }],
        ['a document\'s list with no default query, though a data source has the document\'s name', { module: 'admin', document: 'Group', query: null }],
        ['a default query with no document', { module: 'admin', document: null, query: null, defaultQuery: 'qContacts' }],
        ['a document of a module the desktop knows only from a loaded view', { module: 'time', document: 'Timesheet', query: null, defaultQuery: 'Timesheet' }],
        ['a query that has no data source, though the menu lists its document', { module: 'admin', document: null, query: 'Contact', defaultQuery: null }],
        ['a global of that name that is not a data source', { module: 'admin', document: null, query: 'qFake', defaultQuery: null }],
        ['a default query whose global is not a data source', { module: 'admin', document: 'Contact', query: null, defaultQuery: 'qFake' }],
        ['a name that is not plain', { module: 'admin', document: null, query: 'q.Tags', defaultQuery: null }],
        ['a default query that is not plain', { module: 'admin', document: 'Contact', query: null, defaultQuery: 'q.Contacts' }],
        ['a default query that would reach another global', { module: 'admin', document: 'Contact', query: null, defaultQuery: 'qContacts;alert(1)' }],
        ['a default query that is not text', { module: 'admin', document: 'Contact', query: null, defaultQuery: ['qContacts'] }],
        ['an Object property for a default query', { module: 'admin', document: 'Contact', query: null, defaultQuery: 'constructor' }],
        ['__proto__ for a default query', { module: 'admin', document: 'Contact', query: null, defaultQuery: '__proto__' }],
        ['a default query starting with a digit', { module: 'admin', document: 'Contact', query: null, defaultQuery: '1qContacts' }],
        ['no name', { module: 'admin', document: null, query: null, defaultQuery: null }],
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
