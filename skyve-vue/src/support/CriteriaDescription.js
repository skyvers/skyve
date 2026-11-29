import { applyConverters } from './Converters';
import { desktopSnapshotCriteria, hasRelativeDate, isRelativeDate, RELATIVE_DATES, snapshotCriteria, snapshotDate } from './Criteria';
import { formatServerDate, localIso } from './DateFormat';

/**
 * Describes the criteria a list grid sends (see Criteria.js), such as a snapshot's, for people to read:
 * "Issued To contains "Geary" and Status = Completed". The description is built from the criteria the grid applies,
 * so it says what the grid filters, including a hidden column's filter and a desktop (SmartClient) snapshot's
 * criteria, and it reads them as the server applies them (SmartClientListServlet). It is built when shown, from the
 * list's current columns: a field shows its column's header, and a value is shown as its column shows it (an
 * option's label, a date or time through the column's converter), except a number, shown as entered, as a number
 * converter may round it or drop its sign.
 * Nothing is left out: a field that is not a column of the list shows its name, an operator with no label shows its
 * own name, an operator the server doesn't apply says so, and criteria that cannot be read are described as such.
 */

/** What each criteria operator reads as, after the field. */
const OPERATOR_LABELS = {
    equals: '=',
    iEquals: '=',
    notEqual: '≠',
    iNotEqual: '≠',
    lessThan: '<',
    lessOrEqual: '≤',
    greaterThan: '>',
    greaterOrEqual: '≥',
    contains: 'contains',
    iContains: 'contains',
    substring: 'contains',
    notContains: "doesn't contain",
    iNotContains: "doesn't contain",
    startsWith: 'starts with',
    iStartsWith: 'starts with',
    notStartsWith: "doesn't start with",
    iNotStartsWith: "doesn't start with",
    endsWith: 'ends with',
    iEndsWith: 'ends with',
    notEndsWith: "doesn't end with",
    iNotEndsWith: "doesn't end with",
    exact: '=',
    isNull: 'is empty',
    notNull: 'is not empty',
    isBlank: 'is blank',
    notBlank: 'is not blank',
    inSet: 'is one of',
    notInSet: 'is not one of',
    between: 'is between',
    iBetween: 'is between',
    betweenInclusive: 'is from',
    iBetweenInclusive: 'is from'
};

/** Operators with no value. */
const NO_VALUE = new Set(['isNull', 'notNull', 'isBlank', 'notBlank']);

/**
 * The wildcard operators the server applies as equals, and as not equals, on a column that isn't text (a date, time,
 * number, boolean, option or association): it can't match part of such a value (SmartClientListServlet). The server
 * does the same for a dynamic domain column, which the column definitions don't mark, and which the grid can't filter.
 */
const WILDCARD_EQUALS = new Set(['iContains', 'iEndsWith', 'iEquals', 'iregexp', 'iStartsWith', 'regexp', 'startsWith',
                                    'substring']);
const WILDCARD_NOT_EQUAL = new Set(['iNotContains', 'iNotEndsWith', 'iNotEqual', 'iNotStartsWith']);
const NOT_TEXT = new Set(['date', 'dateTime', 'timestamp', 'time', 'numeric', 'boolean', 'enum', 'association']);

/** Operators of a range, with a start and an end. */
const RANGE = new Set(['between', 'iBetween', 'betweenInclusive', 'iBetweenInclusive']);

/** Operators the server doesn't apply (regular expressions, patterns and field comparisons): it adds nothing for them. */
const NOT_APPLIED = /^(i?regexp|i?(Matches|Contains|StartsWith|EndsWith)Pattern|matchesPattern|containsPattern|startsWithPattern|endsWithPattern|.*Field)$/;

/** How many top-level criteria a short description shows before saying how many more there are. */
const SHORT_PARTS = 3;

/** The description of criteria that can't be read. */
export const UNREADABLE = "Filtered (the details can't be shown)";

/** What is said of a desktop snapshot the grid doesn't apply (see describeSnapshot's notApplied). */
export const RELATIVE_NOT_APPLIED = 'Not applied here (it uses a relative date)';

/**
 * Describes criteria.
 *
 * @param {Object} criteria an AdvancedCriteria ({ operator, criteria: [...] }) or one criterion
 *                  ({ fieldName, operator, value, start, end }), as the grid sends them; null for none
 * @param {Map} columnDefinitionsMap the list's column definitions by field (header, type, converter, enumValues)
 * @returns {{ parts: String[], joiner: String, negated: Boolean, text: String }} the description of each top-level
 *          criterion, the word joining them ('and' or 'or'), whether none of them may hold (Match None: the server
 *          negates each and ANDs them) and the whole description; null when there are no criteria
 */
export function describeCriteria(criteria, columnDefinitionsMap) {

    if (! criteria) {
        return null;
    }
    try {
        const group = isGroup(criteria) ? criteria : { operator: 'and', criteria: [criteria] };
        const children = group.criteria.filter(Boolean);
        if (children.length === 0) {
            return null;
        }
        const negated = (group.operator === 'not');
        const joiner = (negated || (group.operator === 'or')) ? 'or' : 'and';
        // a group among other criteria is in brackets, so "(A or B) and C" can't read as "A or (B and C)"
        const alone = (children.length === 1);
        const parts = children.map(child => describe(child, columnDefinitionsMap, alone)).filter(Boolean);
        if (parts.length === 0) {
            return null;
        }
        return { parts, joiner, negated, text: joined(parts, joiner, negated) };
    }
    catch (e) {
        console.warn('Could not describe criteria', criteria, e);
        return { parts: [UNREADABLE], joiner: 'and', negated: false, text: UNREADABLE };
    }
}

/**
 * Describes what a snapshot filters when it is selected (see snapshotCriteria in Criteria.js); a snapshot whose state
 * can't be read is described as such.
 *
 * @param {Object} snapshot the snapshot's state
 * @param {Map} columnDefinitionsMap the list's column definitions by field
 * @returns {Object} as describeCriteria returns, with notApplied true for a desktop snapshot the grid doesn't apply
 */
export function describeSnapshot(snapshot, columnDefinitionsMap) {

    try {
        const description = describeCriteria(snapshotCriteria(snapshot, columnDefinitionsMap), columnDefinitionsMap);
        // a desktop snapshot with a relative date isn't applied (see userCriteria in Criteria.js)
        const notApplied = hasRelativeDate(desktopSnapshotCriteria(snapshot, columnDefinitionsMap));
        return notApplied ? { ...description, notApplied } : description;
    }
    catch (e) {
        console.warn('Could not describe snapshot', snapshot, e);
        return { parts: [UNREADABLE], joiner: 'and', negated: false, text: UNREADABLE };
    }
}

/**
 * Describes criteria in short: the first few top-level criteria, then how many more ("and 2 more"); the full
 * description is for a tooltip.
 *
 * @param {Object} description what describeCriteria returned (or null)
 * @returns {String} the short description, or '' for none
 */
export function shortDescription(description) {

    if (! description) {
        return '';
    }
    const { parts, joiner, negated } = description;
    const shown = parts.slice(0, SHORT_PARTS);
    if (parts.length > SHORT_PARTS) {
        shown.push(`${parts.length - SHORT_PARTS} more`);
    }
    return joined(shown, joiner, negated);
}

/**
 * Joins descriptions: by the joiner, or for Match None as "not (A or B)", as the server negates each and ANDs them.
 */
function joined(parts, joiner, negated) {
    return negated ? `not (${parts.join(' or ')})` : parts.join(` ${joiner} `);
}

function isGroup(criteria) {
    return Array.isArray(criteria?.criteria);
}

/**
 * Describes one criterion or a group of them; a group of several is in brackets unless it is all there is.
 *
 * @param {Object} criterion a criterion or an AdvancedCriteria group
 * @param {Map} columnDefinitionsMap the list's column definitions by field
 * @param {Boolean} alone whether it is the only criterion at its level, so needs no brackets
 * @returns {String} the description, or null for an empty group
 */
function describe(criterion, columnDefinitionsMap, alone) {

    if (isGroup(criterion)) {
        return describeGroup(criterion, columnDefinitionsMap, alone);
    }

    const { fieldName } = criterion;
    const operator = appliedOperator(criterion.operator, columnDefinitionsMap?.get(fieldName));
    const field = fieldLabel(fieldName, columnDefinitionsMap);
    if (NOT_APPLIED.test(operator ?? '')) {
        // a field comparison's value is another field
        const other = operator.endsWith('Field') ?
                        fieldLabel(criterion.value, columnDefinitionsMap) :
                        display(fieldName, criterion.value, columnDefinitionsMap);
        return `${field} ${operator} ${other} (not applied)`;
    }
    const label = (Object.hasOwn(OPERATOR_LABELS, operator ?? '') ? OPERATOR_LABELS[operator] : operator) ?? '?';
    if (NO_VALUE.has(operator)) {
        return `${field} ${label}`;
    }
    if (blank(criterion.value) && ! RANGE.has(operator)) {
        // the server adds nothing for a comparison with no value
        return `${field} ${label} (no value, not applied)`;
    }
    if (RANGE.has(operator)) {
        return describeRange(field, label, criterion, operator, columnDefinitionsMap);
    }
    return `${field} ${label} ${display(fieldName, criterion.value, columnDefinitionsMap)}`;
}

/**
 * The operator the server applies: a wildcard on a column that isn't text as equals or not equals.
 *
 * @param {String} operator the criterion's operator
 * @param {Object} column the column definition, or undefined for a field not in the list
 * @returns {String} the operator applied
 */
function appliedOperator(operator, column) {
    if (NOT_TEXT.has(column?.type) || column?.enumValues) {
        if (WILDCARD_EQUALS.has(operator)) {
            return 'equals';
        }
        if (WILDCARD_NOT_EQUAL.has(operator)) {
            return 'notEqual';
        }
    }
    return operator;
}

/**
 * Describes a range as the server applies it: between its ends, or open-ended from or to the one end it has, or not
 * at all with neither.
 */
function describeRange(field, label, criterion, operator, columnDefinitionsMap) {

    const { fieldName, start, end } = criterion;
    const inclusive = operator.endsWith('Inclusive');
    if (! blank(start) && ! blank(end)) {
        return `${field} ${label} ${display(fieldName, start, columnDefinitionsMap)} ${inclusive ? 'to' : 'and'} ` +
            display(fieldName, end, columnDefinitionsMap);
    }
    if (! blank(start)) {
        return `${field} ${inclusive ? '≥' : '>'} ${display(fieldName, start, columnDefinitionsMap)}`;
    }
    if (! blank(end)) {
        return `${field} ${inclusive ? '≤' : '<'} ${display(fieldName, end, columnDefinitionsMap)}`;
    }
    return `${field} ${label} (no value, not applied)`;
}

/**
 * Describes a group of criteria: a day on a date time column as that day, else its criteria joined, in brackets when
 * there are several among other criteria.
 *
 * @param {Object} group the AdvancedCriteria group
 * @param {Map} columnDefinitionsMap the list's column definitions by field
 * @param {Boolean} alone whether it is the only criterion at its level
 * @returns {String} the description, or null for an empty group
 */
function describeGroup(group, columnDefinitionsMap, alone) {

    const day = describeDay(group, columnDefinitionsMap);
    if (day) {
        return day;
    }
    const negated = (group.operator === 'not');
    const children = group.criteria.filter(Boolean)
        .map(child => describe(child, columnDefinitionsMap, false))
        .filter(Boolean);
    if (children.length === 0) {
        return null;
    }
    const inner = joined(children, (group.operator === 'or') ? 'or' : 'and', negated);
    return (alone || (children.length < 2) || negated) ? inner : `(${inner})`;
}

/**
 * Describes the criteria the grid sends for a day on a date time column (see dayCriteria in Criteria.js) as that
 * day: Equals is "on" the day, Not Equals "not on" it; or null when the group is not one of those.
 */
function describeDay(group, columnDefinitionsMap) {

    const c = group.criteria;
    const sameField = (c.length >= 2) && c.every(x => x && (x.fieldName === c[0].fieldName) && ! isGroup(x));
    if (! sameField) {
        return null;
    }
    const field = fieldLabel(c[0].fieldName, columnDefinitionsMap);
    // a whole day: from one midnight to the next
    const oneDayApart = (start, end) => (start instanceof Date) && (end instanceof Date) &&
        (start.getTime() === new Date(start.getFullYear(), start.getMonth(), start.getDate()).getTime()) &&
        (new Date(start.getFullYear(), start.getMonth(), start.getDate() + 1).getTime() === end.getTime());
    if ((group.operator === 'and') && (c.length === 2) &&
            (c[0].operator === 'greaterOrEqual') && (c[1].operator === 'lessThan') && oneDayApart(c[0].value, c[1].value)) {
        return `${field} on ${dayText(c[0].fieldName, c[0].value, columnDefinitionsMap)}`;
    }
    if ((group.operator === 'or') && (c.length === 3) &&
            (c[0].operator === 'lessThan') && (c[1].operator === 'greaterOrEqual') && (c[2].operator === 'isNull') &&
            oneDayApart(c[0].value, c[1].value)) {
        return `${field} not on ${dayText(c[0].fieldName, c[0].value, columnDefinitionsMap)} (or empty)`;
    }
    return null;
}

/**
 * A day as the column shows it: through its converter (a column filtered by day shows only the date), else as
 * dd MMM yyyy.
 */
function dayText(fieldName, day, columnDefinitionsMap) {
    const column = columnDefinitionsMap?.get(fieldName);
    return column?.converter ?
            String(converted(fieldName, localIso(day), column)) :
            formatServerDate(localIso(day), 'dd MMM yyyy');
}

/**
 * A relative date as it reads: its shortcut's words, or the relative date itself, marked as relative.
 */
function relativeDateText(val) {
    const relative = val.value;
    if (relative == null) {
        return 'a relative date';
    }
    return `${Object.hasOwn(RELATIVE_DATES, relative) ? RELATIVE_DATES[relative] : relative} (relative date)`;
}

/**
 * Whether a criterion's value is missing: none, or blank text, which the server ignores.
 */
function blank(val) {
    return (val === null) || (val === undefined) || ((typeof val === 'string') && (val.trim() === ''));
}

/**
 * The column header for a field, or the field itself, marked, when it is not a column of the list.
 */
function fieldLabel(fieldName, columnDefinitionsMap) {
    return columnDefinitionsMap?.get(fieldName)?.header || `${fieldName ?? '?'} (not in this list)`;
}

/**
 * A value as its column shows it: an option's label, a boolean as Yes or No, a date or time through the column's
 * converter, a number as entered (a number typed into a filter is text), text in quotes; a list of values joined.
 */
function display(fieldName, val, columnDefinitionsMap) {

    if (Array.isArray(val)) {
        return val.map(v => display(fieldName, v, columnDefinitionsMap)).join(', ');
    }
    if ((val === null) || (val === undefined) || (val === '')) {
        return '(nothing)';
    }
    if (typeof val === 'boolean') {
        return val ? 'Yes' : 'No';
    }
    if (isRelativeDate(val)) {
        return relativeDateText(val);
    }
    const column = columnDefinitionsMap?.get(fieldName);
    if (column?.type === 'association') {
        // its value is the record's id, which means nothing to a reader
        return '(a selected record)';
    }
    if (((typeof val === 'number') || (column?.type === 'numeric')) && ! column?.enumValues) {
        // as entered: a number converter may round it or drop its sign, and a number too long for JavaScript loses
        // digits, either of which would misstate the filter
        return String(val);
    }
    if (((column?.type === 'dateTime') || (column?.type === 'timestamp')) && (typeof val === 'string')) {
        // a desktop snapshot's date time, read as the grid sends it
        return shownValue(fieldName, snapshotDate(val) ?? val, column);
    }
    return shownValue(fieldName, val, column);
}

/**
 * A value that isn't a number or a record as its column shows it: through its options or converter; a date or time,
 * an option or a value of a field not in the list that looks like a date or time as it is, text in quotes.
 */
function shownValue(fieldName, val, column) {

    let shown = (val instanceof Date) ? localIso(val) : val;
    // a date, time, number or option, not text; a field not in the list goes by what its value looks like
    const plain = (typeof shown === 'number') || (val instanceof Date) || NOT_TEXT.has(column?.type) ||
        ((! column) && isServerDateOrTime(shown));
    if (column?.enumValues || column?.converter) {
        shown = converted(fieldName, shown, column);
    }
    else if (val instanceof Date) {
        shown = formatServerDate(shown, (val.getHours() || val.getMinutes() || val.getSeconds()) ? 'dd MMM yyyy HH:mm' : 'dd MMM yyyy');
    }
    return plain ? String(shown) : `"${shown}"`;
}

/**
 * A value as the grid shows it in the column's cells: through its option labels or converter (see applyConverters).
 */
function converted(fieldName, val, column) {
    const row = { [fieldName]: val };
    applyConverters(row, new Map([[fieldName, { enumValues: column.enumValues, converter: column.converter }]]));
    return row[fieldName];
}

function isServerDateOrTime(val) {
    return (typeof val === 'string') && (/^\d{4}-\d{2}-\d{2}(T.*)?$/.test(val) || /^\d{2}:\d{2}(:\d{2})?$/.test(val));
}
