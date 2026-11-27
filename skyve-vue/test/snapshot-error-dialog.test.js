// @vitest-environment jsdom
// A failed snapshot call reaches the list grid's error dialog in two parts: plain text (what succeeded first, or the
// client's own message) and the server's sanitised markup, which the dialog shows with v-html as it shows the list
// servlet's errors. SnapshotPicker.failed() splits the failure and ListGrid.showErrorMessage() takes the two parts.
import { describe, expect, it, vi } from 'vitest';
import SnapshotPicker from '../src/SnapshotPicker.vue';
import ListGrid from '../src/ListGrid.vue';
import { SnapshotError } from '../src/service/SnapshotService';

/** What the picker emits for a failure: its failed() run against a stand-in that records $emit. */
function emitted(err, done) {
    const picker = { $emit: vi.fn() };
    vi.spyOn(console, 'warn').mockImplementation(() => {});
    SnapshotPicker.methods.failed.call(picker, err, done);
    return picker.$emit.mock.calls;
}

describe('a failed snapshot call, as the picker emits it', () => {
    const MARKUP = 'The Snapshot operation was unsuccessful<br/><ul><li>It&#39;s <b>bold</b></li></ul>';

    it("passes the server's markup on as markup, with no text", () => {
        expect(emitted(new SnapshotError("It's bold", { html: MARKUP }))).toEqual([['failed', '', MARKUP]]);
    });

    it("says what succeeded first as text, then the server's markup", () => {
        expect(emitted(new SnapshotError("It's bold", { html: MARKUP }), 'The snapshot was saved.'))
            .toEqual([['failed', 'The snapshot was saved.', MARKUP]]);
    });

    it('gives a failure without server markup as text only', () => {
        expect(emitted(new SnapshotError('The snapshot could not be saved.'), 'Done.'))
            .toEqual([['failed', 'Done.\nThe snapshot could not be saved.', '']]);
        expect(emitted(new TypeError('<b>not markup</b>')))
            .toEqual([['failed', 'The snapshot operation was unsuccessful.', '']]);
    });
});

describe("the grid's error dialog", () => {
    it('takes the text as plain text and the markup as markup, replacing what it showed', () => {
        const grid = { errorMessage: 'old', errorText: 'old' };
        ListGrid.methods.showErrorMessage.call(grid, 'Done.', '<b>bold</b>');
        expect(grid).toEqual({ errorMessage: 'Done.', errorText: '<b>bold</b>' });
        ListGrid.methods.showErrorMessage.call(grid, 'Text only');
        expect(grid).toEqual({ errorMessage: 'Text only', errorText: '' });
    });
});
