// The list columns and filters the criteria description tests share (CriteriaDescription.test.js,
// snapshot-criteria.test.js).

/**
 * The columns of a list: text, enum, boolean, a number with options, an association, a number and a time with
 * converters, a date and a day-filtered date time.
 */
export const COLUMNS = new Map([
    ['issueTo', { field: 'issueTo', header: 'Issued To', type: 'text' }],
    ['status', { field: 'status', header: 'Status', type: 'enum',
                    enumValues: [{ value: 'C', label: 'Completed' }, { value: 'R', label: 'Created' }] }],
    ['active', { field: 'active', header: 'Active', type: 'boolean' }],
    ['priority', { field: 'priority', header: 'Priority', type: 'numeric',
                    enumValues: [{ value: '1', label: 'Low' }, { value: '3', label: 'High' }] }],
    ['owner', { field: 'owner', header: 'Owner', type: 'association' }],
    ['amount', { field: 'amount', header: 'Amount', type: 'numeric', converter: 'Decimal10Integer' }],
    ['start', { field: 'start', header: 'Start', type: 'time', converter: 'HH_MI' }],
    ['due', { field: 'due', header: 'Due', type: 'date', converter: 'DD_MMM_YYYY' }],
    ['scheduled', { field: 'scheduled', header: 'Scheduled', type: 'dateTime', converter: 'DD_MMM_YYYY',
                    calendar: { dateFormat: 'dd-M-yy', showTime: false } }]
]);

/**
 * A column filter with one value, as the DataTable holds it.
 *
 * @param {String} matchMode the match mode
 * @param {*} value the value
 */
export function filter(matchMode, value) {
    return { operator: 'and', constraints: [{ value, matchMode }] };
}
