import { toRaw } from 'vue';
import { MatchModes } from './MatchModes';

/**
 * The criteria the list grid sends for its column filters, and for a snapshot. The grid's fetch and the snapshot
 * descriptions (see CriteriaDescription.js) both build their criteria here, so a description says what the grid
 * applies.
 */

/**
 * The criteria for a filter on a date time or timestamp column whose converter shows only the date (its filter
 * calendar takes a day): the day the user sees, as the server compares date times exactly.
 * Equals is the whole day (from its start to the next day's), Not Equals outside it (or no value), Before before it
 * starts and After after it ends; any other match mode compares with the day's start.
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
        default:
            return compare(matchMode, start);
    }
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
        const calendar = columnDefinitionsMap?.get(columnName)?.calendar;
        const byDay = (calendar?.dateFormat != null) && (! calendar.showTime);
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
export function reviveFilterDates(filters, columnDefinitionsMap) {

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
 * Puts back as a Date a constraint's value that is an ISO 8601 string; leaves any other value as it is.
 *
 * @param {Object} constraint the constraint, changed in place
 */
function reviveDate(constraint) {

    if ((typeof constraint.value === 'string') && (constraint.value !== '')) {
        const date = new Date(constraint.value);
        if (!Number.isNaN(date.getTime())) {
            constraint.value = date;
        }
    }
}

/**
 * The criteria a snapshot applies when it is selected, as the grid sends them: its SmartClient criteria (a snapshot
 * saved in the desktop UI) as they are, otherwise its column filters joined by its Match All/Any.
 * The snapshot is not changed.
 *
 * @param {Object} snapshot the snapshot's state (filters, operator, smartClientCriteria, ...)
 * @param {Map} columnDefinitionsMap the list's column definitions by field
 * @returns {Object} the criteria (an AdvancedCriteria), or null when the snapshot filters nothing
 */
export function snapshotCriteria(snapshot, columnDefinitionsMap) {

    if (snapshot?.smartClientCriteria) {
        return userCriteria(snapshot.smartClientCriteria);
    }
    // A copy, as the dates are revived in place. structuredClone refuses the reactive proxy Vue makes of a snapshot the
    // picker holds, so the copy is of the raw object behind it (whose nested values are raw too).
    const filters = reviveFilterDates(structuredClone(toRaw(snapshot?.filters ?? {})), columnDefinitionsMap);
    return userCriteria(null, filterCriteria(filters, columnDefinitionsMap), snapshot?.operator);
}

/**
 * The user's criteria, as the grid sends them (fetchFormData) and describes them: a desktop (SmartClient) snapshot's
 * criteria when one is selected, as a group, otherwise the column filters joined by Match All/Any.
 *
 * @param {Object} smartClientCriteria a desktop snapshot's criteria (an AdvancedCriteria or one criterion), or null
 * @param {Array} [columnCriteria] the column filter criteria (see filterCriteria)
 * @param {String} [operator] 'and' (Match All, the default) or 'or' (Match Any) for the column filters
 * @returns {Object} the AdvancedCriteria, or null when there are none
 */
export function userCriteria(smartClientCriteria, columnCriteria, operator) {

    if (smartClientCriteria) {
        return Array.isArray(smartClientCriteria.criteria) ?
                smartClientCriteria :
                { _constructor: 'AdvancedCriteria', operator: 'and', criteria: [smartClientCriteria] };
    }
    if (! columnCriteria?.length) {
        return null;
    }
    return { _constructor: 'AdvancedCriteria', operator: operator ?? 'and', criteria: columnCriteria };
}
