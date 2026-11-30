// @vitest-environment jsdom
// What a snapshot filters, as the snapshot picker shows it (the lines at the top of each snapshot's menu and the
// button's tooltip), and what the list grid filters (its "Filtered by" line), both described from the criteria the
// grid sends (support/Criteria.js, support/CriteriaDescription.js). The components' methods run against stand-ins.
import { describe, expect, it } from 'vitest';
import SnapshotPicker from '../src/SnapshotPicker.vue';
import ListGrid from '../src/ListGrid.vue';
import { COLUMNS, desktopDay, filter } from './support/criteriaFixtures';
import { describeSnapshot } from '../src/support/CriteriaDescription';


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

describe('a desktop snapshot with a relative date', () => {
    const relative = snapshot('Rel', { smartClientCriteria: { _constructor: 'AdvancedCriteria', operator: 'and',
        criteria: [{ fieldName: 'scheduled', operator: 'equals', value: { _constructor: 'RelativeDate', value: '$today' } }] } });

    it("says in its menu that it isn't applied here, and why", () => {
        expect(picker().criteriaItems(relative)).toEqual(['Not applied here (it uses a relative date):',
            'Scheduled = today (relative date)']);
    });

    it("says so in the button's tooltip when it is selected", () => {
        expect(picker(relative).buttonTitle())
            .toBe('Rel: Not applied here (it uses a relative date): Scheduled = today (relative date)');
    });

    it('says so when the server made its criteria column filters, as it does for simple ones', () => {
        const converted = snapshot('After today', { operator: 'and', filters: { status: filter('equals', 'R'),
            scheduled: filter('greaterThan', { _constructor: 'RelativeDate', value: '$today' }) } });

        expect(picker().criteriaItems(converted)).toEqual(['Not applied here (it uses a relative date):',
            'Matches all of:', 'Status = Created', 'Scheduled > today (relative date)']);
    });

    it('says only that it is not applied here when it has an unsupported filter too', () => {
        const both = snapshot('Both', { smartClientCriteria: { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [
            { fieldName: 'issueTo', operator: 'iregexp', value: '^G' },
            { fieldName: 'scheduled', operator: 'equals', value: { _constructor: 'RelativeDate', value: '$today' } }] } });

        expect(picker().criteriaItems(both)[0]).toBe('Not applied here (it uses a relative date):');
    });

    it('can\'t be updated when selected, as other desktop snapshots can\'t; a snapshot of column filters can', () => {
        const converted = snapshot('After today', { filters: {
            scheduled: filter('greaterThan', { _constructor: 'RelativeDate', value: '$today' }) } });
        const mine = snapshot('Mine', { filters: { issueTo: filter('iContains', 'Geary') } });
        const update = (snap) => {
            const stand = { columnDefinitionsMap: COLUMNS, selectedSnapshot: snap, snapshots: [snap], loading: false };
            stand.criteriaItems = (s) => SnapshotPicker.methods.criteriaItems.call(stand, s);
            stand.describe = (s) => SnapshotPicker.methods.describe.call(stand, s);
            const item = SnapshotPicker.computed.items.call(stand).find(i => i.label === snap.name);
            return item.items.find(i => i.label === 'Update Snapshot').disabled;
        };

        expect([update(converted), update(relative), update(mine)]).toEqual([true, true, false]);
    });

    it('is described in full when a range ends on a relative date, and still not applied', () => {
        const range = snapshot('Since', { smartClientCriteria: { fieldName: 'scheduled', operator: 'betweenInclusive',
            start: desktopDay(28), end: { _constructor: 'RelativeDate', value: '$today' } } });

        expect(picker().criteriaItems(range)).toEqual(['Not applied here (it uses a relative date):',
            'Scheduled is from 28-Nov-2026 to today (relative date)']);
    });

    it('is not taken for one by text that starts with $, even a relative date shortcut', () => {
        const dollars = snapshot('Dollars', { filters: { issueTo: filter('iContains', '$AUD') } });
        const shortcut = snapshot('Today', { filters: { issueTo: filter('iContains', '$today') } });

        expect(picker().criteriaItems(dollars)).toEqual(['Issued To contains "$AUD"']);
        expect(picker().criteriaItems(shortcut)).toEqual(['Issued To contains "$today"']);
    });
});

describe("a desktop snapshot with filters the server doesn't support", () => {
    const partly = snapshot('Partly', { smartClientCriteria: { _constructor: 'AdvancedCriteria', operator: 'or', criteria: [
        { fieldName: 'status', operator: 'equals', value: 'R' },
        { fieldName: 'issueTo', operator: 'iregexp', value: '^G' }] } });

    it('says in its menu that it is partly applied, above its criteria', () => {
        expect(picker().criteriaItems(partly)).toEqual(["Partly applied (some filters aren't supported):", 'Matches any of:',
            'Status = Created', 'Issued To iregexp "^G" (not applied)']);
    });

    it("says so in the button's tooltip when it is selected", () => {
        expect(picker(partly).buttonTitle()).toBe("Partly: Partly applied (some filters aren't supported): " +
            'Status = Created or Issued To iregexp "^G" (not applied)');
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
    /** What the toolbar says of the selected desktop snapshot. */
    function message(state) {
        const stand = { columnDefinitionsMap: COLUMNS, smartClientCriteria: null, filters: {}, ...state };
        stand.skyveCriteria = ListGrid.computed.skyveCriteria.call(stand);
        stand.criteriaDescription = ListGrid.computed.criteriaDescription.call(stand);
        return ListGrid.computed.desktopSnapshotMessage.call(stand);
    }
    const NOT_APPLIED = 'Not applied here (it uses a relative date)';
    /** The grid's state once a snapshot (as the server lists it) is selected (snapshotChanged). */
    function selected(state) {
        const stand = { columnDefinitionsMap: COLUMNS, columns: [...COLUMNS.values()], $refs: { datatable: {} },
            setStorageItem: () => {}, defaultColumns: () => [] };
        stand.initFilters = (incoming) => ListGrid.methods.initFilters.call(stand, incoming);
        ListGrid.methods.snapshotChanged.call(stand, snapshot('Selected', state));
        return stand;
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

    it("sends none of a desktop snapshot's criteria when it has a relative date, and says the list isn't filtered", () => {
        const relative = { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [
            { fieldName: 'status', operator: 'equals', value: 'R' },
            { fieldName: 'scheduled', operator: 'greaterThan', value: { _constructor: 'RelativeDate', value: '$weekAgo' } }] };
        const stand = { smartClientCriteria: relative };

        expect(fetched(stand)).toEqual({ operator: null, criteria: [] });
        expect(message(stand).text).toBe(NOT_APPLIED);
        expect(message(stand).title).toContain("the list isn't filtered");
    });

    describe("sends a desktop snapshot's day filter as the days' range, as the desktop does", () => {
        const day = (d) => new Date(2026, 10, d).toISOString();
        const clause = (operator, value) => ({ fieldName: 'scheduled', operator, value });
        const group = (operator, ...criteria) => ({ _constructor: 'AdvancedCriteria', operator, criteria });
        const sentFor = (criterion) => fetched({ smartClientCriteria: { _constructor: 'AdvancedCriteria', operator: 'and',
            criteria: [criterion] } }).criteria[0];
        const on29 = desktopDay(29);

        it.each([
            ['equals', group('and', clause('greaterOrEqual', day(29)), clause('lessThan', day(30)))],
            ['notEqual', group('or', clause('lessThan', day(29)), clause('greaterOrEqual', day(30)),
                { fieldName: 'scheduled', operator: 'isNull' })],
            ['lessThan', clause('lessThan', day(29))],
            ['lessOrEqual', clause('lessThan', day(30))],
            ['greaterThan', clause('greaterOrEqual', day(30))],
            ['greaterOrEqual', clause('greaterOrEqual', day(29))]
        ])('%s', (operator, expected) => {
            expect(sentFor(clause(operator, on29))).toEqual(expected);
        });

        it.each([
            ['between', on29, desktopDay(32), [clause('greaterOrEqual', day(30)), clause('lessThan', day(32))]],
            ['betweenInclusive', on29, desktopDay(32), [clause('greaterOrEqual', day(29)), clause('lessThan', day(33))]],
            ['iBetweenInclusive', on29, undefined, [clause('greaterOrEqual', day(29))]],
            ['between', undefined, on29, [clause('lessThan', day(29))]]
        ])('%s from %s to %s', (operator, start, end, bounds) => {
            expect(sentFor({ fieldName: 'scheduled', operator, start, end })).toEqual(group('and', ...bounds));
        });

        it('as the day where the user is for a date alone (a SmartClient logical date)', () => {
            expect(sentFor(clause('equals', '2026-11-29'))).toEqual(group('and', clause('greaterOrEqual', day(29)),
                clause('lessThan', day(30))));
        });

        it('as it is otherwise: no day, another operator, or not a day column', () => {
            const unchanged = [{ fieldName: 'scheduled', operator: 'between' }, clause('equals', 'not a date'),
                clause('isNull'), clause('iContains', on29), { fieldName: 'due', operator: 'equals', value: on29 }];

            expect(unchanged.map(sentFor)).toEqual(unchanged);
        });
    });

    it("applies other snapshots, which don't say they aren't applied", () => {
        const desktop = selected({ smartClientCriteria: { fieldName: 'status', operator: 'equals', value: 'R' } });
        const mine = selected({ filters: { issueTo: filter('iContains', 'Geary') } });

        expect(message(desktop)).toEqual({ text: "This desktop snapshot's filters can't be changed here", title: null });
        expect(mine.smartClientCriteria).toBeNull();
        expect(fetched(desktop).criteria).toEqual([{ fieldName: 'status', operator: 'equals', value: 'R' }]);
        expect(describeSnapshot({ filters: { issueTo: filter('iContains', 'Geary') } }, COLUMNS).warning).toBeUndefined();
    });

    it('says when the server applies only some, or none, of a desktop snapshot', () => {
        const status = { fieldName: 'status', operator: 'equals', value: 'R' };
        const pattern = { fieldName: 'issueTo', operator: 'iregexp', value: '^G' };
        const group = (...criteria) => ({ smartClientCriteria: { _constructor: 'AdvancedCriteria', operator: 'and', criteria } });

        const partly = message(group(status, pattern));
        expect(partly.text).toBe("Partly applied (some filters aren't supported)");
        expect(partly.title).toContain('marked (not applied)');
        expect(message(group(pattern))).toEqual({ text: "Not applied (its filters aren't supported)",
            title: "None of this desktop snapshot's filters are supported, so the list isn't filtered. " +
                'Choose No Snapshot to filter it.' });
    });

    it("offers column filters except while a desktop snapshot's criteria replace them", () => {
        const canFilter = (stand, col) => ListGrid.methods.canFilter.call({ showFilter: true, ...stand }, col);
        const converted = selected({ filters: {
            scheduled: filter('greaterThan', { _constructor: 'RelativeDate', value: '$today' }) } });
        const mine = selected({ filters: { issueTo: filter('iContains', 'Geary') } });

        expect(canFilter(converted, { filterable: true })).toBe(false);
        expect(canFilter(mine, { filterable: true })).toBe(true);
        expect(canFilter(mine, { filterable: false })).toBe(false);
        expect(canFilter({ ...mine, showFilter: false }, { filterable: true })).toBe(false);
    });

    it("sends a desktop snapshot's day filters the server made column filters as the days' ranges", () => {
        const converted = { filters: { scheduled: { operator: 'and', constraints: [
            { value: new Date(2026, 10, 28).toISOString(), matchMode: 'greaterOrEqual' }, // a local midnight, as JSON
            { value: desktopDay(29), matchMode: 'lessOrEqual' }] } } };

        expect(fetched(selected(converted))).toEqual({ operator: 'and', criteria: [{ _constructor: 'AdvancedCriteria',
            operator: 'and', criteria: [
                { fieldName: 'scheduled', operator: 'greaterOrEqual', value: new Date(2026, 10, 28).toISOString() },
                { fieldName: 'scheduled', operator: 'lessThan', value: new Date(2026, 10, 30).toISOString() }] }] });
    });

    it("applies no column filters from a snapshot whose filters compare with a relative date, and says so", () => {
        const converted = { operator: 'and', filters: { status: filter('equals', 'R'),
            scheduled: filter('greaterThan', { _constructor: 'RelativeDate', value: '$today' }) } };
        const stand = selected(converted);

        expect(fetched(stand)).toEqual({ operator: null, criteria: [] });
        expect(message(stand).text).toBe(NOT_APPLIED);
        expect(stand.filters.status).toEqual({ operator: 'and', constraints: [{ value: null, matchMode: 'equals' }] });
    });

    it("saves a converted desktop snapshot's own filters in a snapshot made from it, and in a copy of that", () => {
        const filters = { scheduled: filter('greaterThan', { _constructor: 'RelativeDate', value: '$today' }) };
        const stand = selected({ filters });
        stand.defaultColumns = () => [];
        stand.selectedColumns = [];

        const copy = ListGrid.computed.snapshotState.call(stand);
        // a copy of the copy too: the copy holds the filters alone, and is converted the same way when selected
        const copied = selected(copy);
        Object.assign(copied, { defaultColumns: () => [], selectedColumns: [] });
        const copyOfCopy = ListGrid.computed.snapshotState.call(copied);

        // with the other columns' empty filters, as the grid saves its own filters
        for (const saved of [copy, copyOfCopy]) {
            expect([saved.filters.scheduled, saved.smartClientCriteria, Object.keys(saved.filters).sort()])
                .toEqual([filters.scheduled, null, [...COLUMNS.keys()].sort()]);
        }
        expect(message(copied).text).toBe(NOT_APPLIED);
        ListGrid.methods.initFilters.call(stand, {});
        expect(ListGrid.computed.snapshotState.call(stand).filters).not.toEqual(filters);
    });

    it("sends, shows and describes a variant domain column's saved filters as the Contains or Not Contains they mean", () => {
        for (const [saved, applied, text] of [['iStartsWith', 'iContains', 'Reviewer contains "Ann"'],
                ['iContains', 'iContains', 'Reviewer contains "Ann"'],
                ['notEqual', 'iNotContains', 'Reviewer doesn\'t contain "Ann"'],
                ['iNotEqual', 'iNotContains', 'Reviewer doesn\'t contain "Ann"']]) {
            const state = { filters: { issueTo: filter('iStartsWith', 'G'), reviewer: filter(saved, 'Ann') } };
            const stand = selected(state);

            expect(stand.filters.reviewer).toEqual(filter(applied, 'Ann'));
            expect(fetched(stand).criteria).toEqual([{ fieldName: 'issueTo', operator: 'iStartsWith', value: 'G' },
                { fieldName: 'reviewer', operator: applied, value: 'Ann' }]);
            expect(describeSnapshot(state, COLUMNS).parts).toEqual(['Issued To starts with "G"', text]);
            expect(state.filters.reviewer).toEqual(filter(saved, 'Ann')); // describing it doesn't change it
        }
    });

    it("restores the DataTable's own filters on a variant domain column the same way", () => {
        const stand = { columnDefinitionsMap: COLUMNS };

        ListGrid.methods.stateRestore.call(stand, { filters: { reviewer: filter('iEndsWith', 'Ann') } });

        expect(stand.filters.reviewer).toEqual(filter('iContains', 'Ann'));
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

    it('is not shown when the server applies none of the criteria, and is when it applies some', () => {
        const status = { fieldName: 'status', operator: 'equals', value: 'R' };
        const pattern = { fieldName: 'issueTo', operator: 'iregexp', value: '^G' };
        const group = (...criteria) => ({ smartClientCriteria: { _constructor: 'AdvancedCriteria', operator: 'and', criteria } });

        expect(grid(group(pattern)).short).toBe('');
        expect(grid(group(status, pattern)).short).toBe('Status = Created and Issued To iregexp "^G" (not applied)');
        expect(grid({}).short).toBe('');
    });
});
