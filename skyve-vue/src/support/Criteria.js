import { toRaw } from 'vue';
import { MatchModes } from './MatchModes';
import { parseServerDate } from './DateFormat';

/**
 * The criteria the list grid sends for its column filters, and for a snapshot. The grid's fetch and the snapshot
 * descriptions (see CriteriaDescription.js) both build their criteria here, so a description says what the grid
 * applies.
 */

/**
 * The criteria for a filter on a date time or timestamp column whose converter shows only the date (its filter
 * calendar takes a day): the day the user sees, as the server compares date times exactly.
 * Equals is the whole day (from its start to the next day's), Not Equals outside it (or no value), Before before it
 * starts, After after it ends and Less Than Or Equal before it ends; any other match mode compares with the day's
 * start.
 *
 * @param {String} fieldName the column's field
 * @param {String} matchMode the filter's match mode (see MatchModes.js)
 * @param {Date} day the day (its time is ignored)
 */
function dayCriteria(fieldName, matchMode, day) {

    const start = new Date(day.getFullYear(), day.getMonth(), day.getDate());
    const end = new Date(day.getFullYear(), day.getMonth(), day.getDate() + 1);
    const compare = (operator, value) => ({ fieldName, operator, value });
    switch (matchMode) {
        case MatchModes.MODES.EQUALS:
            return { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [compare('greaterOrEqual', start), compare('lessThan', end)] };
        case MatchModes.MODES.NOT_EQUALS: // also a row with no value, as a negation is
            return { _constructor: 'AdvancedCriteria', operator: 'or', criteria: [compare('lessThan', start), compare('greaterOrEqual', end), { fieldName, operator: 'isNull' }] };
        case MatchModes.MODES.GREATER_THAN:
            return compare('greaterOrEqual', end);
        case MatchModes.MODES.LESS_THAN_OR_EQUAL_TO: // not offered by the grid, but a desktop snapshot's can be
            return compare('lessThan', end);
        default:
            return compare(matchMode, start);
    }
}

/**
 * Whether a column is filtered by the day: a date time or timestamp column whose converter shows only the date (its
 * filter calendar takes a day, see dayCriteria).
 *
 * @param {Object} [column] the column's definition
 * @returns {Boolean} whether it is filtered by the day
 */
function isDayColumn(column) {
    return ((column?.type === 'dateTime') || (column?.type === 'timestamp')) &&
            (column.calendar?.dateFormat != null) && (! column.calendar.showTime);
}

/**
 * Converts the DataTable's column filters to the criteria sent to Skyve: one criterion per column with one value, or
 * an AdvancedCriteria group (the column's own And/Or) for a column with several; a constraint with no value is left
 * out.
 *
 * @param {Object} filters the DataTable's filters, by field: { operator, constraints: [{ value, matchMode }] }
 * @param {Map} columnDefinitionsMap the list's column definitions by field (see ListGrid's columnDefinitionsMap)
 * @returns {Array} the criteria, empty when no column is filtered
 */
export function filterCriteria(filters, columnDefinitionsMap) {

    const criteria = [];

    for (const [columnName, columnFilter] of Object.entries(filters ?? {})) {

        const { operator, constraints } = columnFilter;

        // Ignore constraints with no value: the server ignores a blank one too
        const nonNullConstraints = constraints.filter(con => String(con.value ?? '').trim() !== '');

        // A date time or timestamp column filtered by a day compares with the whole day
        const byDay = isDayColumn(columnDefinitionsMap?.get(columnName));
        const createCriteria = (constraint) => (byDay && (constraint.value instanceof Date)) ?
            dayCriteria(columnName, constraint.matchMode, constraint.value) :
            {
                'fieldName': columnName,
                'value': constraint.value,
                'operator': constraint.matchMode
            };

        if (nonNullConstraints.length == 1) {
            criteria.push(createCriteria(nonNullConstraints[0]));
        }
        else if (nonNullConstraints.length > 1) {
            // with the column's own And/Or
            criteria.push({
                "_constructor": "AdvancedCriteria",
                "operator": operator,
                "criteria": nonNullConstraints.map(createCriteria)
            });
        }
    }

    return criteria;
}

/**
 * Puts back as Dates the values of restored filters on date time and timestamp columns, which come back as
 * ISO 8601 strings (a snapshot is JSON): their calendars take a Date, and show a string as it is.
 * Date and time columns keep their strings (yyyy-MM-dd, HH:mm:ss), which their calendars take.
 * The filters are changed in place.
 *
 * @param {Object} filters the filters, by field
 * @param {Map} columnDefinitionsMap the list's column definitions by field
 * @returns the filters
 */
function reviveFilterDates(filters, columnDefinitionsMap) {

    for (const [field, filter] of Object.entries(filters ?? {})) {
        const type = columnDefinitionsMap?.get(field)?.type;
        if ((type == 'dateTime') || (type == 'timestamp')) {
            for (const constraint of filter?.constraints ?? []) {
                reviveDate(constraint);
            }
        }
    }
    return filters;
}

/**
 * The match modes the grid has offered that the server treats as "does not contain" on a containsOnly column; it
 * treats the others as "contains" (SmartClientListServlet: transformWildcardFilterOperator, then notEqual is
 * notInSet). Not Equals (notEqual) was offered on such a column when it reported a numeric type.
 */
const NEGATIVE_MATCH_MODES = new Set([
    MatchModes.MODES.NOT_CONTAINS,
    MatchModes.MODES.TEXT_NOT_EQUALS,
    MatchModes.MODES.NOT_EQUALS
]);

/**
 * Shows a restored filter on a containsOnly column with the mode the server applies to it: one saved before such
 * columns offered only Contains and Not Contains (say Starts With) shows as Contains, and a negative one as Not
 * Contains. The filters are changed in place.
 *
 * @param {Object} filters the filters, by field
 * @param {Map} columnDefinitionsMap the list's column definitions by field
 * @returns the filters
 */
function reviveContainsOnlyMatchModes(filters, columnDefinitionsMap) {

    for (const [field, filter] of Object.entries(filters ?? {})) {
        if (columnDefinitionsMap?.get(field)?.containsOnly) {
            for (const constraint of filter?.constraints ?? []) {
                constraint.matchMode = NEGATIVE_MATCH_MODES.has(constraint.matchMode) ?
                                            MatchModes.MODES.NOT_CONTAINS :
                                            MatchModes.MODES.CONTAINS;
            }
        }
    }
    return filters;
}

/**
 * Restored filters as the grid shows and sends them: their dates put back (see reviveFilterDates), and their match
 * modes on containsOnly columns (see reviveContainsOnlyMatchModes). The filters are changed in place.
 *
 * @param {Object} filters the filters, by field
 * @param {Map} columnDefinitionsMap the list's column definitions by field
 * @returns the filters
 */
export function reviveFilters(filters, columnDefinitionsMap) {
    return reviveContainsOnlyMatchModes(reviveFilterDates(filters, columnDefinitionsMap), columnDefinitionsMap);
}

/**
 * Puts back as a Date a constraint's value that is an ISO 8601 date or date time (see snapshotDate); leaves any other
 * value as it is.
 *
 * @param {Object} constraint the constraint, changed in place
 */
function reviveDate(constraint) {

    const date = (typeof constraint.value === 'string') ? snapshotDate(constraint.value) : null;
    if (date) {
        constraint.value = date;
    }
}

/**
 * The criteria a snapshot applies when it is selected, as the grid sends them: a desktop snapshot's (see
 * desktopSnapshotCriteria and desktopCriteria), otherwise its column filters joined by its Match All/Any.
 * A desktop snapshot with a relative date has its criteria here, to describe them, though the grid sends none of them
 * (see userCriteria). The snapshot is not changed.
 *
 * @param {Object} snapshot the snapshot's state (filters, operator, smartClientCriteria, ...)
 * @param {Map} columnDefinitionsMap the list's column definitions by field
 * @returns {Object} the criteria (an AdvancedCriteria), or null when the snapshot filters nothing
 */
export function snapshotCriteria(snapshot, columnDefinitionsMap) {

    const desktop = desktopSnapshotCriteria(snapshot, columnDefinitionsMap);
    if (desktop) {
        return desktopCriteria(desktop, columnDefinitionsMap);
    }
    // A copy, as the dates are revived in place. structuredClone refuses the reactive proxy Vue makes of a snapshot the
    // picker holds, so the copy is of the raw object behind it (whose nested values are raw too).
    const filters = reviveFilters(structuredClone(toRaw(snapshot?.filters ?? {})), columnDefinitionsMap);
    return userCriteria(null, filterCriteria(filters, columnDefinitionsMap), snapshot?.operator);
}

/**
 * A desktop (SmartClient) snapshot's own criteria, which the grid applies as the desktop does (see userCriteria): its
 * SmartClient criteria, or its column filters as criteria when they compare with a relative date. The server makes a
 * desktop snapshot's simple criteria column filters, keeping their values, and a relative date can't go in a column's
 * filter.
 *
 * @param {Object} snapshot the snapshot's state (filters, operator, smartClientCriteria, ...)
 * @param {Map} [columnDefinitionsMap] the list's column definitions by field
 * @returns {Object} the criteria (an AdvancedCriteria or one criterion), or null for a snapshot of column filters
 */
export function desktopSnapshotCriteria(snapshot, columnDefinitionsMap) {

    if (snapshot?.smartClientCriteria) {
        return snapshot.smartClientCriteria;
    }
    const filters = toRaw(snapshot?.filters ?? {});
    const relative = Object.values(filters).some(filter => filter.constraints.some(c => isRelativeDate(c.value)));
    // the filters' own values (not revived): desktopCriteria reads their dates as a desktop snapshot's
    return relative ? userCriteria(null, filterCriteria(filters, columnDefinitionsMap), snapshot.operator) : null;
}

/**
 * The user's criteria, as the grid sends them (fetchFormData) and describes them: a desktop (SmartClient) snapshot's
 * criteria when one is selected (see desktopCriteria), otherwise the column filters joined by Match All/Any. None for
 * a desktop snapshot with a relative date: applying only the rest of it would list rows the snapshot doesn't.
 *
 * @param {Object} smartClientCriteria a desktop snapshot's criteria (an AdvancedCriteria or one criterion), or null
 * @param {Array} [columnCriteria] the column filter criteria (see filterCriteria)
 * @param {String} [operator] 'and' (Match All, the default) or 'or' (Match Any) for the column filters
 * @param {Map} [columnDefinitionsMap] the list's column definitions by field, for a desktop snapshot's day filters
 * @returns {Object} the AdvancedCriteria, or null when there are none
 */
export function userCriteria(smartClientCriteria, columnCriteria, operator, columnDefinitionsMap) {

    if (smartClientCriteria) {
        return hasRelativeDate(smartClientCriteria) ? null : desktopCriteria(smartClientCriteria, columnDefinitionsMap);
    }
    if (! columnCriteria?.length) {
        return null;
    }
    return { _constructor: 'AdvancedCriteria', operator: operator ?? 'and', criteria: columnCriteria };
}

/**
 * How SmartClient's relative date shortcuts (ISC_Core.js), a RelativeDate's value, read.
 */
export const RELATIVE_DATES = Object.freeze({
    $now: 'now', $today: 'today', $startOfToday: 'the start of today', $endOfToday: 'the end of today',
    $yesterday: 'yesterday', $startOfYesterday: 'the start of yesterday', $endOfYesterday: 'the end of yesterday',
    $tomorrow: 'tomorrow', $startOfTomorrow: 'the start of tomorrow', $endOfTomorrow: 'the end of tomorrow',
    $weekAgo: 'a week ago', $weekFromNow: 'a week from now', $monthAgo: 'a month ago', $monthFromNow: 'a month from now',
    $startOfWeek: 'the start of this week', $endOfWeek: 'the end of this week',
    $startOfMonth: 'the start of this month', $endOfMonth: 'the end of this month',
    $startOfQuarter: 'the start of this quarter', $endOfQuarter: 'the end of this quarter',
    $startOfYear: 'the start of this year', $endOfYear: 'the end of this year'
});

/**
 * Whether a value is a SmartClient relative date (such as Today): a RelativeDate object, as a desktop snapshot stores
 * one. A shortcut on its own ('$today') is not taken for one, as it could be text a user filtered by.
 *
 * @param {*} value the value
 * @returns {Boolean} whether it is a relative date
 */
export function isRelativeDate(value) {
    return value?._constructor === 'RelativeDate';
}

/**
 * Whether criteria compare with a relative date anywhere: the desktop resolves those to dates before each fetch
 * (DataSource.convertRelativeDates), which the grid can't do yet.
 *
 * @param {Object} criteria criteria, or a group of them
 * @returns {Boolean} whether they hold a relative date
 */
export function hasRelativeDate(criteria) {

    if (Array.isArray(criteria?.criteria)) {
        return criteria.criteria.some(hasRelativeDate);
    }
    // a list of values (such as inSet's) is searched too
    return [criteria?.value, criteria?.start, criteria?.end].flat().some(isRelativeDate);
}

/**
 * A desktop (SmartClient) snapshot's criteria as the desktop sends them, as far as the grid can: as a group, with each
 * clause on a column filtered by the day (see isDayColumn) made that day's range (see dayCriteria), as the desktop's
 * BizUtil.dayCriteria does. A clause with a relative date is left as it is (see hasRelativeDate).
 *
 * @param {Object} smartClientCriteria the snapshot's criteria (an AdvancedCriteria or one criterion)
 * @param {Map} [columnDefinitionsMap] the list's column definitions by field
 * @returns {Object} the AdvancedCriteria; the snapshot's own are not changed
 */
function desktopCriteria(smartClientCriteria, columnDefinitionsMap) {

    // the raw object behind a reactive snapshot: its nested values are raw too
    const raw = toRaw(smartClientCriteria);
    const group = Array.isArray(raw.criteria) ? raw : { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [raw] };
    return desktopDays(group, columnDefinitionsMap);
}

/** The comparisons the desktop makes a day's range (BizUtil.dayCriteria); dayCriteria makes them the same way. */
const DAY_COMPARISONS = new Set(['equals', 'notEqual', 'lessThan', 'lessOrEqual', 'greaterThan', 'greaterOrEqual']);

/** The desktop's ranges, and whether each takes in its end days (BizUtil.dayCriteria). */
const DAY_RANGES = new Map([['between', false], ['iBetween', false], ['betweenInclusive', true], ['iBetweenInclusive', true]]);

/**
 * A desktop clause (or group) with each clause on a day column made its days' range (see desktopCriteria).
 *
 * @param {Object} clause the clause or group
 * @param {Map} [columnDefinitionsMap] the list's column definitions by field
 * @returns {Object} the clause converted, or as it is when it isn't a date comparison on a day column
 */
function desktopDays(clause, columnDefinitionsMap) {

    if (Array.isArray(clause.criteria)) {
        return { ...clause, criteria: clause.criteria.map(child => desktopDays(child, columnDefinitionsMap)) };
    }
    if (! isDayColumn(columnDefinitionsMap?.get(clause.fieldName)) || hasRelativeDate(clause)) {
        return clause;
    }
    if (DAY_RANGES.has(clause.operator)) {
        return dayRange(clause);
    }
    const day = snapshotDate(clause.value);
    return (day && DAY_COMPARISONS.has(clause.operator)) ? dayCriteria(clause.fieldName, clause.operator, day) : clause;
}

/**
 * A desktop range on a day column as its days' range: between is after the start day and before the end day,
 * inclusive takes in both days, and a missing end is open.
 *
 * @param {Object} clause the range clause (see DAY_RANGES)
 * @returns {Object} the range's bounds, or the clause as it is when it has neither a start nor an end day
 */
function dayRange(clause) {

    const inclusive = DAY_RANGES.get(clause.operator);
    const start = snapshotDate(clause.start);
    const end = snapshotDate(clause.end);
    const bounds = [];
    if (start) {
        bounds.push(dayCriteria(clause.fieldName, inclusive ? 'greaterOrEqual' : 'greaterThan', start));
    }
    if (end) {
        bounds.push(dayCriteria(clause.fieldName, inclusive ? 'lessOrEqual' : 'lessThan', end));
    }
    return bounds.length ? { _constructor: 'AdvancedCriteria', operator: 'and', criteria: bounds } : clause;
}

/**
 * A snapshot's date value as a Date: a Date as it is, or an ISO 8601 date or date time (a snapshot is JSON). A date
 * time with no offset is UTC, as SmartClient writes one (Date.toSchemaDate) and the server reads one; a date alone (a
 * SmartClient logical date) is that day where the user is.
 *
 * @param {*} value the value
 * @returns {Date} the date, or null for anything else, such as a relative date
 */
export function snapshotDate(value) {

    if (value instanceof Date) {
        return value;
    }
    if ((typeof value !== 'string') || ! /^\d{4}-\d{2}-\d{2}/.test(value)) {
        return null;
    }
    const parsed = parseServerDate(value);
    if (! parsed) {
        return null;
    }
    // with no offset, the parsed date holds the value's fields as its UTC fields: for a date time, the UTC instant
    const d = parsed.date;
    return (parsed.local && (value.length === 10)) ? new Date(d.getUTCFullYear(), d.getUTCMonth(), d.getUTCDate()) : d;
}
