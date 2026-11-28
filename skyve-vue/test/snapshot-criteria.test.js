// @vitest-environment jsdom
// What a snapshot filters, as the snapshot picker shows it (the lines at the top of each snapshot's menu and the
// button's tooltip), and what the list grid filters (its "Filtered by" line), both described from the criteria the
// grid sends (support/Criteria.js, support/CriteriaDescription.js). The components' methods run against stand-ins.
import { describe, expect, it } from 'vitest';
import SnapshotPicker from '../src/SnapshotPicker.vue';
import ListGrid from '../src/ListGrid.vue';
import { COLUMNS, filter } from './support/criteriaFixtures';


/** A saved snapshot as the server lists it: its state is JSON. */
function snapshot(name, state) {
    return { bizId: name, name, snapshot: JSON.parse(JSON.stringify(state)) };
}

/** The picker's methods and computed values, run with the list's columns and the snapshots last loaded. */
function picker(selectedSnapshot = null, snapshots = []) {
    const stand = { columnDefinitionsMap: COLUMNS, selectedSnapshot, snapshots };
    stand.describe = (snap) => SnapshotPicker.methods.describe.call(stand, snap);
    return {
        criteriaItems: (snap) => SnapshotPicker.methods.criteriaItems.call(stand, snap).map(item => item.label),
        buttonTitle: () => SnapshotPicker.computed.buttonTitle.call(stand)
    };
}

describe("a snapshot's menu", () => {
    it('lists what it filters, one line each, under Match All or Any', () => {
        const all = snapshot('Geary completed', { operator: 'and', filters: {
            issueTo: filter('iContains', 'Geary'), status: filter('equals', 'C') } });
        const any = snapshot('Either', { operator: 'or', filters: {
            issueTo: filter('iContains', 'Geary'), status: filter('equals', 'R') } });

        expect(picker().criteriaItems(all)).toEqual(['Matches all of:', 'Issued To contains "Geary"', 'Status = Completed']);
        expect(picker().criteriaItems(any)).toEqual(['Matches any of:', 'Issued To contains "Geary"', 'Status = Created']);
    });

    it('says when a snapshot filters nothing, and lists one filter on its own', () => {
        expect(picker().criteriaItems(snapshot('All', { filters: {} }))).toEqual(['No filters']);
        expect(picker().criteriaItems(snapshot('Mine', { filters: { issueTo: filter('iContains', 'Geary') } })))
            .toEqual(['Issued To contains "Geary"']);
    });

    it("lists a desktop snapshot's criteria, which the grid applies instead of column filters", () => {
        const desktop = snapshot('Desktop', { smartClientCriteria: { _constructor: 'AdvancedCriteria', operator: 'and',
            criteria: [{ fieldName: 'status', operator: 'notEqual', value: 'C' }, { fieldName: 'issueTo', operator: 'notNull' }] } });

        expect(picker().criteriaItems(desktop)).toEqual(['Matches all of:', 'Status ≠ Completed', 'Issued To is not empty']);
    });

    it('counts the criteria past the first six', () => {
        const criteria = Array.from({ length: 8 }, (_, i) => ({ fieldName: 'issueTo', operator: 'iContains', value: `n${i}` }));
        const many = snapshot('Many', { smartClientCriteria: { _constructor: 'AdvancedCriteria', operator: 'or', criteria } });

        const items = picker().criteriaItems(many);

        expect(items).toHaveLength(8);
        expect(items[0]).toBe('Matches any of:');
        expect(items[7]).toBe('and 2 more');
    });
});

describe("a snapshot's menu, for criteria it can't read or that match none", () => {
    it('says a snapshot whose state it cannot read is unreadable, and still lists the others', () => {
        const broken = snapshot('Broken', { filters: { issueTo: { operator: 'and', constraints: 'not a list' } } });
        const fine = snapshot('Fine', { filters: { issueTo: filter('iContains', 'Geary') } });

        expect([picker().criteriaItems(broken), picker().criteriaItems(fine)])
            .toEqual([["Filtered (the details can't be shown)"], ['Issued To contains "Geary"']]);
    });

    it("heads a desktop Match None snapshot's criteria with Matches none of", () => {
        const none = snapshot('None', { smartClientCriteria: { _constructor: 'AdvancedCriteria', operator: 'not',
            criteria: [{ fieldName: 'status', operator: 'equals', value: 'C' }] } });

        expect(picker().criteriaItems(none)).toEqual(['Matches none of:', 'Status = Completed']);
    });
});

describe("the snapshot button's tooltip", () => {
    it('describes the selected snapshot as the list of snapshots last loaded has it, after an update', () => {
        const selected = snapshot('Mine', { filters: { issueTo: filter('iContains', 'Geary') } });
        const updated = snapshot('Mine', { filters: { issueTo: filter('iContains', 'Sadleir') } });

        expect(picker(selected, [updated]).buttonTitle()).toBe('Mine: Issued To contains "Sadleir"');
    });

    it("gives the selected snapshot's name and what it filters in full", () => {
        const selected = snapshot('Geary', { filters: { issueTo: filter('iContains', 'Geary') } });

        expect(picker(selected).buttonTitle()).toBe('Geary: Issued To contains "Geary"');
        expect(picker(snapshot('All', { filters: {} })).buttonTitle()).toBe('All: no filters');
        expect(picker().buttonTitle()).toBe('No snapshot');
    });
});

describe('what the list grid sends', () => {
    /** The grid's fetch form, run against its state: the operator and the criteria sent. */
    function fetched(state) {
        const stand = { dataSource: 'q', firstRow: 0, endRow: 50, summarySelection: '', contextId: null, sortColumns: [],
            params: [], filters: {}, columnDefinitionsMap: COLUMNS, smartClientCriteria: null,
            selectedTopLevelOperator: 'and', ...state };
        stand.skyveCriteria = ListGrid.computed.skyveCriteria.call(stand);
        const form = ListGrid.computed.fetchFormData.call(stand);
        return { operator: form.get('operator'), criteria: form.getAll('criteria').map(c => JSON.parse(c)) };
    }
    const desktop = { _constructor: 'AdvancedCriteria', operator: 'or',
        criteria: [{ fieldName: 'status', operator: 'equals', value: 'R' }, { fieldName: 'active', operator: 'equals', value: true }] };

    it("sends a desktop snapshot's criteria with their operator, which the server needs to read them", () => {
        expect(fetched({ smartClientCriteria: desktop })).toEqual({ operator: 'or', criteria: desktop.criteria });
    });

    it("ANDs a desktop snapshot's criteria with the view's filter parameters", () => {
        const param = { name: 'issueTo', operator: 'equals', value: 'ACHC\\joanne' };

        expect(fetched({ smartClientCriteria: desktop, params: [param] })).toEqual({ operator: 'and',
            criteria: [{ fieldName: 'issueTo', operator: 'equals', value: 'ACHC\\joanne' }, desktop] });
    });

    it('sends the column filters by Match All or Any', () => {
        expect(fetched({ filters: { issueTo: filter('iContains', 'Geary') }, selectedTopLevelOperator: 'or' }))
            .toEqual({ operator: 'or', criteria: [{ fieldName: 'issueTo', operator: 'iContains', value: 'Geary' }] });
    });
});

describe("the list grid's Filtered by line", () => {
    /** The grid's computed values, run against its state. */
    function grid(state) {
        const stand = { columnDefinitionsMap: COLUMNS, smartClientCriteria: null, selectedTopLevelOperator: 'and', ...state };
        stand.skyveCriteria = ListGrid.computed.skyveCriteria.call(stand);
        stand.criteriaDescription = ListGrid.computed.criteriaDescription.call(stand);
        return { description: stand.criteriaDescription, short: ListGrid.computed.criteriaDescriptionShort.call(stand) };
    }

    it('describes the column filters by Match All or Any, and nothing when none are set', () => {
        const filters = { issueTo: filter('iContains', 'Geary'), status: filter('equals', 'C') };

        expect(grid({ filters }).short).toBe('Issued To contains "Geary" and Status = Completed');
        expect(grid({ filters, selectedTopLevelOperator: 'or' }).short).toBe('Issued To contains "Geary" or Status = Completed');
        expect(grid({ filters: { issueTo: filter('iContains', '') } }).description).toBeNull();
    });

    it("describes a desktop snapshot's criteria, which the grid sends instead of its column filters", () => {
        const smartClientCriteria = { _constructor: 'AdvancedCriteria', operator: 'and',
                                        criteria: [{ fieldName: 'status', operator: 'equals', value: 'R' }] };

        expect(grid({ smartClientCriteria, filters: { issueTo: filter('iContains', 'Geary') } }).short).toBe('Status = Created');
    });
});
