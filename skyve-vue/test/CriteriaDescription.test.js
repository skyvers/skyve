// The descriptions of a list grid's criteria (support/CriteriaDescription.js), built from the criteria the grid sends
// (support/Criteria.js), so a snapshot's description says what selecting it filters.
import { describe, expect, it } from 'vitest';
import { reactive } from 'vue';
import { filterCriteria, hasRelativeDate, snapshotCriteria, userCriteria } from '../src/support/Criteria';
import { describeCriteria, shortDescription, UNREADABLE } from '../src/support/CriteriaDescription';
import { COLUMNS, desktopDay, filter } from './support/criteriaFixtures';

describe('describeCriteria', () => {
    it('describes no criteria as nothing', () => {
        expect(describeCriteria(null, COLUMNS)).toBeNull();
        expect(describeCriteria({ _constructor: 'AdvancedCriteria', operator: 'and', criteria: [] }, COLUMNS)).toBeNull();
    });

    it('names each column by its header and joins them by Match All', () => {
        const criteria = userCriteria(null, filterCriteria({
            issueTo: filter('iContains', 'Geary'),
            status: filter('equals', 'C')
        }, COLUMNS), 'and');

        const description = describeCriteria(criteria, COLUMNS);

        expect(description.parts).toEqual(['Issued To contains "Geary"', 'Status = Completed']);
        expect(description.text).toBe('Issued To contains "Geary" and Status = Completed');
    });

    it('joins by Match Any with or', () => {
        const criteria = userCriteria(null, filterCriteria({
            issueTo: filter('iStartsWith', 'Jo'),
            active: filter('equals', true)
        }, COLUMNS), 'or');

        expect(describeCriteria(criteria, COLUMNS).text).toBe('Issued To starts with "Jo" or Active = Yes');
    });

    it("brackets a column's own And/Or group of values", () => {
        const criteria = userCriteria(null, filterCriteria({
            status: { operator: 'or', constraints: [{ value: 'C', matchMode: 'equals' }, { value: 'R', matchMode: 'equals' }] },
            issueTo: filter('iNotContains', 'Leah')
        }, COLUMNS), 'and');

        expect(describeCriteria(criteria, COLUMNS).text)
            .toBe("(Status = Completed or Status = Created) and Issued To doesn't contain \"Leah\"");
    });

    it("shows dates and times as their columns' converters do, and numbers as entered, which a converter may round",
        () => {
            const criteria = userCriteria(null, filterCriteria({
                amount: filter('greaterThan', '-1500.25'),
                due: filter('lessThan', '2026-11-29'),
                start: filter('equals', '14:30:00')
            }, COLUMNS), 'and');

            expect(describeCriteria(criteria, COLUMNS).parts).toEqual(['Amount > -1500.25', 'Due < 29-Nov-2026',
                'Start = 02:30 PM']);
        });

    it('reads a wildcard on a column that is not text as the server applies it: equals or not equals', () => {
        const criteria = { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [
            { fieldName: 'status', operator: 'iContains', value: 'C' },
            { fieldName: 'amount', operator: 'iNotStartsWith', value: 10 },
            { fieldName: 'amount', operator: 'iregexp', value: 12 },
            { fieldName: 'owner', operator: 'iContains', value: 'U1' },
            { fieldName: 'issueTo', operator: 'iStartsWith', value: 'Jo' }
        ] };

        expect(describeCriteria(criteria, COLUMNS).parts).toEqual(['Status = Completed', 'Amount ≠ 10', 'Amount = 12',
            'Owner = (a selected record)', 'Issued To starts with "Jo"']);
    });

    it('shows a number typed into a filter exactly as typed, even one too long for a JavaScript number', () => {
        const criteria = userCriteria(null, filterCriteria({ amount: filter('equals', '12345678901234567') }, COLUMNS));

        expect(describeCriteria(criteria, COLUMNS).text).toBe('Amount = 12345678901234567');
    });

    it("shows an option's label on a number column with options", () => {
        const criteria = userCriteria(null, filterCriteria({ priority: filter('equals', 3) }, COLUMNS));

        expect(describeCriteria(criteria, COLUMNS).text).toBe('Priority = High');
    });

    it('reads a range with one end as open-ended, and one with neither as not applied, as the server does', () => {
        const criteria = { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [
            { fieldName: 'amount', operator: 'betweenInclusive', start: 10 },
            { fieldName: 'amount', operator: 'between', end: 20 },
            { fieldName: 'amount', operator: 'between' }
        ] };

        expect(describeCriteria(criteria, COLUMNS).parts).toEqual(['Amount ≥ 10', 'Amount < 20',
            'Amount is between (no value, not applied)']);
    });

    it("leaves a text column's value in quotes, even one that looks like a date", () => {
        const criteria = userCriteria(null, filterCriteria({ issueTo: filter('iStartsWith', '2026-11-29') }, COLUMNS));

        expect(describeCriteria(criteria, COLUMNS).text).toBe('Issued To starts with "2026-11-29"');
    });

    it('describes a day on a date time column as that day, as the grid filters it', () => {
        const day = new Date(2026, 10, 29, 15, 30);
        const on = userCriteria(null, filterCriteria({ scheduled: filter('equals', day) }, COLUMNS));
        const notOn = userCriteria(null, filterCriteria({ scheduled: filter('notEqual', day) }, COLUMNS));

        expect(describeCriteria(on, COLUMNS).text).toBe('Scheduled on 29-Nov-2026');
        expect(describeCriteria(notOn, COLUMNS).text).toBe('Scheduled not on 29-Nov-2026 (or empty)');
    });

    it('describes a range as a day only when it runs from one midnight to the next', () => {
        const fromThreePm = { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [
            { fieldName: 'scheduled', operator: 'greaterOrEqual', value: new Date(2026, 10, 29, 15, 0) },
            { fieldName: 'scheduled', operator: 'lessThan', value: new Date(2026, 10, 30) }
        ] };

        expect(describeCriteria(fromThreePm, COLUMNS).text)
            .toBe('Scheduled ≥ 29-Nov-2026 and Scheduled < 30-Nov-2026');
    });

    it('leaves out a filter with only spaces, as the server does, and says a desktop comparison with no value is not applied',
        () => {
            const spaces = userCriteria(null, filterCriteria({ issueTo: filter('iContains', '   ') }, COLUMNS));
            const noValue = { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [
                { fieldName: 'status', operator: 'equals' }] };

            expect([spaces, describeCriteria(noValue, COLUMNS).text]).toEqual([null, 'Status = (no value, not applied)']);
        });

    it('names a field that is not a column of the list, and an operator with no label, as they are', () => {
        const criteria = { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [
            { fieldName: 'retired', operator: 'equals', value: 'Y' },
            { fieldName: 'issueTo', operator: 'iSomethingNew', value: 'x' }
        ] };

        expect(describeCriteria(criteria, COLUMNS).parts)
            .toEqual(['retired (not in this list) = "Y"', 'Issued To iSomethingNew "x"']);
    });

    it('describes empty, set, between and field comparisons', () => {
        const criteria = { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [
            { fieldName: 'issueTo', operator: 'isNull' },
            { fieldName: 'status', operator: 'inSet', value: ['C', 'R'] },
            { fieldName: 'amount', operator: 'betweenInclusive', start: 10, end: 20 },
            { fieldName: 'issueTo', operator: 'notBlank' }
        ] };

        expect(describeCriteria(criteria, COLUMNS).parts).toEqual([
            'Issued To is empty',
            'Status is one of Completed, Created',
            'Amount is from 10 to 20',
            'Issued To is not blank'
        ]);
    });

    it("says which operators the server doesn't apply: regular expressions, patterns and field comparisons", () => {
        const criteria = { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [
            { fieldName: 'due', operator: 'greaterThanField', value: 'scheduled' },
            { fieldName: 'issueTo', operator: 'iregexp', value: '^G' },
            { fieldName: 'issueTo', operator: 'iContainsPattern', value: 'G*y' }
        ] };

        expect(describeCriteria(criteria, COLUMNS).parts).toEqual([
            'Due greaterThanField Scheduled (not applied)',
            'Issued To iregexp "^G" (not applied)',
            'Issued To iContainsPattern "G*y" (not applied)'
        ]);
    });

    it('reads Match None as the server applies it: none of the criteria holds', () => {
        const none = { _constructor: 'AdvancedCriteria', operator: 'not', criteria: [
            { fieldName: 'status', operator: 'equals', value: 'C' },
            { fieldName: 'issueTo', operator: 'iContains', value: 'Geary' }
        ] };
        const nested = { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [
            { fieldName: 'active', operator: 'equals', value: true },
            none
        ] };

        const description = describeCriteria(none, COLUMNS);

        expect([description.negated, description.joiner, description.text, shortDescription(description)]).toEqual([true,
            'or', 'not (Status = Completed or Issued To contains "Geary")',
            'not (Status = Completed or Issued To contains "Geary")']);
        expect(describeCriteria(nested, COLUMNS).text)
            .toBe('Active = Yes and not (Status = Completed or Issued To contains "Geary")');
    });

    it('leaves out an empty group, and has nothing to say for criteria of empty groups only', () => {
        const empty = { _constructor: 'AdvancedCriteria', operator: 'or', criteria: [] };

        expect(describeCriteria({ _constructor: 'AdvancedCriteria', operator: 'and', criteria: [
            { fieldName: 'status', operator: 'equals', value: 'C' }, empty] }, COLUMNS).text).toBe('Status = Completed');
        expect(describeCriteria({ _constructor: 'AdvancedCriteria', operator: 'and', criteria: [empty] }, COLUMNS))
            .toBeNull();
    });

    it('describes nested desktop criteria with their own groups', () => {
        const criteria = { _constructor: 'AdvancedCriteria', operator: 'or', criteria: [
            { fieldName: 'status', operator: 'equals', value: 'C' },
            { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [
                { fieldName: 'issueTo', operator: 'iContains', value: 'Geary' },
                { fieldName: 'active', operator: 'equals', value: false }
            ] },
            { _constructor: 'AdvancedCriteria', operator: 'not', criteria: [
                { fieldName: 'issueTo', operator: 'isNull' }
            ] }
        ] };

        expect(describeCriteria(criteria, COLUMNS).text)
            .toBe('Status = Completed or (Issued To contains "Geary" and Active = No) or not (Issued To is empty)');
        expect(describeCriteria(criteria, COLUMNS).parts[1]).toBe('(Issued To contains "Geary" and Active = No)');
    });

    it('leaves a group unbracketed when it is all there is', () => {
        const criteria = userCriteria(null, filterCriteria({
            status: { operator: 'or', constraints: [{ value: 'C', matchMode: 'equals' }, { value: 'R', matchMode: 'equals' }] }
        }, COLUMNS));

        expect(describeCriteria(criteria, COLUMNS).text).toBe('Status = Completed or Status = Created');
    });

    it('describes criteria it cannot read as such, never as nothing', () => {
        const unreadable = { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [{ get fieldName() { throw new Error('bad'); } }] };

        expect(describeCriteria(unreadable, COLUMNS).text).toBe(UNREADABLE);
    });

    describe('warns of what the server does not support', () => {
        const status = { fieldName: 'status', operator: 'equals', value: 'C' };
        const pattern = { fieldName: 'issueTo', operator: 'iContainsPattern', value: 'G*y' };
        const field = { fieldName: 'due', operator: 'greaterThanField', value: 'scheduled' };
        const noValue = { fieldName: 'status', operator: 'equals', value: null };
        const within = { fieldName: 'location', operator: 'geoWithin', value: 'POINT (1 1)' };
        const noEnds = { fieldName: 'amount', operator: 'between' };
        const group = (operator, ...criteria) => ({ _constructor: 'AdvancedCriteria', operator, criteria });
        const PARTLY = "Partly applied (some filters aren't supported)";
        const NONE = "Not applied (its filters aren't supported)";

        it.each([
            ['nothing unsupported', group('and', status), undefined],
            ['some', group('and', status, pattern), PARTLY],
            ['some, in a nested group', group('or', status, group('and', status, field)), PARTLY],
            ['some, under Match None', group('not', status, pattern), PARTLY],
            ['some, under a nested Match None', group('not', status, group('not', pattern)), PARTLY],
            ['a pattern on a column that is not text', group('and', status, { ...pattern, fieldName: 'status' }), PARTLY],
            ['a pattern on a field not in the list', { ...pattern, fieldName: 'other' }, NONE],
            ['all', group('and', pattern, field), NONE],
            ['one, not in a group', pattern, NONE],
            ['all, besides comparisons with no value', group('and', pattern, noValue, noEnds), NONE],
            ['only comparisons with no value', group('and', noValue, noEnds), undefined],
            ['some, besides an operator that takes no value', group('and', pattern, { fieldName: 'due', operator: 'isNull' }), PARTLY],
            ['some, besides a range with one end', group('and', pattern, { fieldName: 'amount', operator: 'between', end: 5 }), PARTLY],
            ['a geometry operator', group('and', within), undefined],
            ['a geometry operator, under Match None', group('not', within), NONE],
            ['a geometry operator in a group, under Match None', group('not', status, group('or', within)), PARTLY],
            ['a geometry operator, under Match None of Match None', group('not', group('not', within)), undefined],
            ['a regular expression the server makes equals', { fieldName: 'status', operator: 'iregexp', value: 'C' }, undefined]
        ])('%s', (name, criteria, warning) => {
            expect(describeCriteria(criteria, COLUMNS).warning).toBe(warning);
        });

        it('marks a geometry operator only where Match None negates it', () => {
            expect(describeCriteria(group('not', within), COLUMNS).text).toContain('(not applied)');
            expect(describeCriteria(group('not', status, group('or', within)), COLUMNS).parts[1]).toContain('(not applied)');
            expect(describeCriteria(group('not', group('not', within)), COLUMNS).text).not.toContain('(not applied)');
            expect(describeCriteria(group('and', within), COLUMNS).text).not.toContain('(not applied)');
        });
    });
});

describe('shortDescription', () => {
    it('shows the first criteria and how many more there are', () => {
        const description = { parts: ['A', 'B', 'C', 'D', 'E'], joiner: 'and', text: 'A and B and C and D and E' };

        expect(shortDescription(description)).toBe('A and B and C and 2 more');
        expect(shortDescription({ ...description, parts: ['A', 'B'] })).toBe('A and B');
        expect(shortDescription(null)).toBe('');
    });
});

describe('snapshotCriteria', () => {
    it("is a desktop snapshot's SmartClient criteria, not its column filters", () => {
        const smartClientCriteria = { _constructor: 'AdvancedCriteria', operator: 'and',
                                        criteria: [{ fieldName: 'status', operator: 'equals', value: 'C' }] };

        expect(snapshotCriteria({ smartClientCriteria, filters: { issueTo: filter('iContains', 'x') } }, COLUMNS))
            .toEqual(smartClientCriteria);
    });

    it("is a snapshot's column filters joined by its Match All/Any, with its saved dates revived", () => {
        const snapshot = JSON.parse(JSON.stringify({
            operator: 'or',
            filters: {
                issueTo: filter('iContains', 'Geary'),
                scheduled: filter('equals', new Date(2026, 10, 29)),
                status: filter('equals', null)
            }
        }));

        const criteria = snapshotCriteria(snapshot, COLUMNS);

        expect(describeCriteria(criteria, COLUMNS).text).toBe('Issued To contains "Geary" or Scheduled on 29-Nov-2026');
        // the snapshot itself is left as it was saved
        expect(typeof snapshot.filters.scheduled.constraints[0].value).toBe('string');
    });

    it("reads a snapshot the picker holds, which Vue has made reactive", () => {
        const held = reactive(JSON.parse(JSON.stringify({ filters: { issueTo: filter('iContains', 'Geary') } })));

        expect(describeCriteria(snapshotCriteria(held, COLUMNS), COLUMNS).text).toBe('Issued To contains "Geary"');
    });

    it("is a desktop snapshot's single criterion as a group, as the grid sends it", () => {
        const one = { fieldName: 'status', operator: 'equals', value: 'C' };

        expect(userCriteria(one)).toEqual({ _constructor: 'AdvancedCriteria', operator: 'and', criteria: [one] });
    });

    it("makes a desktop snapshot's day filters the days' ranges, as the desktop sends them", () => {
        const smartClientCriteria = { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [
            { fieldName: 'scheduled', operator: 'equals', value: desktopDay(29) },
            { fieldName: 'scheduled', operator: 'lessOrEqual', value: desktopDay(29) },
            { fieldName: 'scheduled', operator: 'betweenInclusive', start: desktopDay(28), end: desktopDay(30) },
            { fieldName: 'due', operator: 'equals', value: '2026-11-29' }
        ] };

        const criteria = snapshotCriteria({ smartClientCriteria }, COLUMNS);

        expect(describeCriteria(criteria, COLUMNS).parts).toEqual(['Scheduled on 29-Nov-2026', 'Scheduled < 30-Nov-2026',
            '(Scheduled ≥ 28-Nov-2026 and Scheduled < 01-Dec-2026)', 'Due = 29-Nov-2026']);
        // the snapshot's own criteria are left as they were saved
        expect(smartClientCriteria.criteria[0].operator).toBe('equals');
    });

    it("finds a desktop snapshot's relative dates, at any depth, and sends none of such a snapshot's criteria", () => {
        const today = { _constructor: 'RelativeDate', value: '$today' };
        const nested = { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [
            { fieldName: 'status', operator: 'equals', value: 'C' },
            { operator: 'or', criteria: [{ fieldName: 'scheduled', operator: 'greaterThan', value: today }] }
        ] };
        const relativeEnd = { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [
            { fieldName: 'scheduled', operator: 'betweenInclusive', start: desktopDay(28), end: today }] };
        const inList = { fieldName: 'scheduled', operator: 'inSet', value: [desktopDay(28), today] };

        expect(hasRelativeDate(nested)).toBe(true);
        expect(hasRelativeDate(relativeEnd)).toBe(true);
        expect(hasRelativeDate(inList)).toBe(true);
        expect(userCriteria(nested, [], 'and', COLUMNS)).toBeNull();
    });

    it('finds none in criteria without relative dates, or in none', () => {
        const absolute = { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [
            { fieldName: 'status', operator: 'equals', value: 'C' },
            { fieldName: 'issueTo', operator: 'iContains', value: '$AUD' },
            { fieldName: 'issueTo', operator: 'iContains', value: '$today' },
            { fieldName: 'scheduled', operator: 'betweenInclusive', start: desktopDay(28) }] };

        expect([hasRelativeDate(absolute), hasRelativeDate(null), hasRelativeDate(undefined)]).toEqual([false, false, false]);
    });

    it('describes a relative date with no value as a relative date', () => {
        expect(describeCriteria({ fieldName: 'scheduled', operator: 'greaterThan', value: { _constructor: 'RelativeDate' } },
            COLUMNS).text).toBe('Scheduled > a relative date');
    });

    it('is nothing for a snapshot that filters nothing', () => {
        expect(snapshotCriteria({ filters: { issueTo: filter('iContains', '') } }, COLUMNS)).toBeNull();
        expect(snapshotCriteria({}, COLUMNS)).toBeNull();
    });
});
