// unsanitiseBinding (src/support/Util.js) turns a SmartClient sanitised binding back into Skyve's for the content
// servlet: _n_ is the index [n], and any other _ is a dot. The cases are the original two-pass behaviour (indexes
// first, then the dots), written out, which a rewrite (one pass, no replaceAll, as SmartClient patches it) must keep.
import { describe, expect, it } from 'vitest';
import { unsanitiseBinding } from '../src/support/Util';

describe('unsanitiseBinding', () => {
    it.each([
        ['a plain binding', 'image', 'image'],
        ['a dotted one', 'contact_image', 'contact.image'],
        ['an index then a field (rows[1].image, as SmartClient writes it)', 'rows_1__image', 'rows[1].image'],
        ['two indexes and fields', 'a_1__b_2__c', 'a[1].b[2].c'],
        ['an empty index', '__', '[]'],
        ['an index alone', '_1_', '[1]'],
        ['two indexes in a row', '_1__2_', '[1][2]'],
        ['an index then digits and a dot', 'a_1_2_', 'a[1]2.'],
        ['nothing', '', '']
    ])('%s: %s is %s', (label, binding, expected) => {
        expect(unsanitiseBinding(binding)).toBe(expected);
    });

    it('takes no binding as an empty one', () => {
        expect(unsanitiseBinding()).toBe('');
    });
});
