<script>
import { PrimeIcons } from 'primevue/api';
import { SnapshotError, SnapshotService } from '@/service/SnapshotService';
import Button from 'primevue/button';
import TieredMenu from 'primevue/tieredmenu';
import { SNAP_KEY_PREFIX } from './support/Util';
import { describeSnapshot, RELATIVE_NOT_APPLIED } from './support/CriteriaDescription';
import { desktopSnapshotCriteria } from './support/Criteria';

const LABEL_CUTOFF = 45;

/** The most criteria a snapshot's menu lists, one per line; the rest are counted. */
const CRITERIA_SHOWN = 6;

function truncateLabel(label) {
    if (label.length < LABEL_CUTOFF) {
        return label;
    }

    return label.substring(0, LABEL_CUTOFF) + '…';
}

export default {
    // Button, Dialog and InputText are registered on the app (see listgrid.js)
    components: { TieredMenu },
    props: {
        documentQuery: String,
        snapshotState: Object,
        // the list's column definitions by field, to describe what each snapshot filters (see CriteriaDescription.js)
        columnDefinitionsMap: Map,
        stateStorage: String,
        stateKey: String
    },
    data() {
        return {
            snapshots: [],
            selectedSnapshot: null,
            showDialog: false,
			loading: false,
            snapshotName: ''
        };
    },
    computed: {
        buttonLabel() {
            const label = this.selectedSnapshot?.name ?? 'None'
            return 'Snapshot: ' + truncateLabel(label);
        },
        /**
         * The button's tooltip: the selected snapshot's name and what it filters, in full, as the list of snapshots
         * last loaded has it (an Update Snapshot reloads the list, not the selection).
         */
        buttonTitle() {
            if (! this.selectedSnapshot) {
                return 'No snapshot';
            }
            const selected = this.snapshots.find(snap => snap.bizId == this.selectedSnapshot.bizId) ?? this.selectedSnapshot;
            const description = this.describe(selected);
            const notApplied = description?.notApplied ? `${RELATIVE_NOT_APPLIED}: ` : '';
            return `${selected.name}: ${notApplied}${description ? description.text : 'no filters'}`;
        },
        disableCreateSubmit() {
            if (!this.snapshotName) {
                return true;
            }

            return (this.snapshotName.length > 255);
        },
        items() {

            // Always available actions
            let menuItems = [
                {
                    label: 'New Snapshot',
                    icon: PrimeIcons.PLUS,
                    command: this.confirmCreate
                },
                {
                    label: 'No Snapshot',
                    icon: PrimeIcons.EYE_SLASH,
                    command: this.clearSnapshot,
                    disabled: !this.selectedSnapshot
                },
            ];

            // Actions for each snapshot coming 
            // from the server
            this.snapshots
                .map(currSnap => {

                    // Only one of Update or Select will be available
                    let optionalAction;
                    if (currSnap.bizId == this?.selectedSnapshot?.bizId) {
                        optionalAction = {
                            label: 'Update Snapshot',
                            icon: PrimeIcons.PENCIL,
                            // not for a desktop snapshot: the grid doesn't hold its criteria as column filters
                            disabled: !! desktopSnapshotCriteria(currSnap.snapshot, this.columnDefinitionsMap),
                            command: () => this.updateSnapshot(currSnap)
                        };
                    } else {
                        optionalAction = {
                            label: 'Select Snapshot',
                            icon: PrimeIcons.CHECK,
                            command: () => this.chooseSnapshot(currSnap)
                        };
                    }

                    let result = {
                        label: truncateLabel(currSnap.name),
                        icon: PrimeIcons.CAMERA,
                        // the menu opens as the list reloads (see beforeShow()): until it answers this is the old list
                        disabled: this.loading,
                        items: [
                            ...this.criteriaItems(currSnap),
                            { separator: true },
                            optionalAction,
                            {
                                label: 'Delete Snapshot',
                                icon: PrimeIcons.DELETELEFT,
                                command: () => this.deleteSnapshot(currSnap)
                            },
                        ]
                    };

                    return result;
                })
                .forEach(s => menuItems.push(s));

            return menuItems;
        }
    },
    methods: {
        /**
         * What a snapshot filters (see CriteriaDescription.js), from the criteria selecting it applies.
         *
         * @returns {Object} the description, or null when it filters nothing
         */
        describe(snapshot) {
            return describeSnapshot(snapshot?.snapshot, this.columnDefinitionsMap);
        },
        /**
         * The lines of a snapshot's menu saying what it filters: that it isn't applied here (a desktop snapshot with a
         * relative date), Match All, Any or None when it joins several (None even for one), then each of its criteria
         * (as many as CRITERIA_SHOWN, then how many more), or No filters.
         */
        criteriaItems(snapshot) {
            const info = (label) => ({ label, disabled: true, class: 'skyve-vue-snapshot-criteria' });
            const description = this.describe(snapshot);
            if (! description) {
                return [info('No filters')];
            }
            const items = [];
            if (description.notApplied) {
                items.push(info(`${RELATIVE_NOT_APPLIED}:`));
            }
            if (description.negated) {
                items.push(info('Matches none of:'));
            }
            else if (description.parts.length > 1) {
                items.push(info((description.joiner === 'or') ? 'Matches any of:' : 'Matches all of:'));
            }
            items.push(...description.parts.slice(0, CRITERIA_SHOWN).map(info));
            if (description.parts.length > CRITERIA_SHOWN) {
                items.push(info(`and ${description.parts.length - CRITERIA_SHOWN} more`));
            }
            return items;
        },
        toggle(event) {
            this.$refs.menu.toggle(event);
        },
        /**
         * Reload the snapshots as the menu opens. Until the list answers, the menu shows the previous list, disabled.
         */
        beforeShow(event) {
			this.reload();
        },
        /**
         * Load the snapshots. On a failure the list is left as it was and the failure is shown (see failed()).
         *
         * @param {String} [done] when reloading after a change, what the change did, said before the failure
         * @returns {Promise<Boolean>} whether the snapshots were loaded
         */
        async reload(done) {
			this.loading = true;
            try {
                const queryObj = { documentQuery: this.documentQuery };
                this.snapshots = await SnapshotService.getSnapshots(queryObj);
                return true;
            }
            catch (err) {
                this.failed(err, done);
                return false;
            }
			finally {
				this.loading = false;
			}
        },
        /**
         * Show a failed snapshot call to the user, in the grid's error dialog (the failed event): plain text, then the
         * server's markup when it gave the message, shown as markup as the grid shows the list's errors.
         *
         * @param {Error} err the failure; a SnapshotError's message (or its html, when it has one) is for the user
         * @param {String} [done] what succeeded before the failure, said first
         */
        failed(err, done) {
            console.warn('Snapshot call failed', err);
            const html = (err instanceof SnapshotError) ? err.html : null;
            if (html) {
                this.$emit('failed', done ?? '', html);
            }
            else {
                const message = (err instanceof SnapshotError) ? err.message : 'The snapshot operation was unsuccessful.';
                this.$emit('failed', done ? `${done}\n${message}` : message, '');
            }
        },
        chooseSnapshot(snapshot) {
            this.selectedSnapshot = snapshot ?? null;
        },
        confirmCreate() {
            this.showDialog = true;
        },
        async createSnapshot() {

            this.showDialog = false;
            const name = this.snapshotName;
            this.snapshotName = '';

            let result;
            try {
                result = await SnapshotService.createSnapshot({
                    documentQuery: this.documentQuery,
                    name: name,
                    snapshot: this.snapshotState
                });
            } catch (err) {
                // nothing is selected, and the name is kept for another try
                this.snapshotName = name;
                this.failed(err);
                return null;
            }

            if (!await this.reload('The snapshot was saved, but the list of snapshots could not be refreshed.')) {
                return null;
            }
            const newSnapshot = this.snapshots.find(snap => snap.bizId == result.bizId);
            this.selectedSnapshot = newSnapshot;

            return newSnapshot;
        },
        async deleteSnapshot(currSnap) {
            try {
                await SnapshotService.deleteSnapshot({ id: currSnap.bizId });
            }
            catch (err) {
                // the snapshot stays listed and selected
                this.failed(err);
                return;
            }
            if (!await this.reload('The snapshot was deleted, but the list of snapshots could not be refreshed.')) {
                this.snapshots = this.snapshots.filter(snap => snap.bizId != currSnap.bizId);
            }
            if (this.selectedSnapshot?.bizId == currSnap?.bizId) {
                this.clearSnapshot();
            }
        },
        async updateSnapshot(currSnap) {
            try {
                await SnapshotService.updateSnapshot({
                    id: currSnap.bizId,
                    snapshot: this.snapshotState
                });
            }
            catch (err) {
                this.failed(err);
                return;
            }

            // The snapshot we just updated will
            // need to be refreshed
            await this.reload('The snapshot was updated, but the list of snapshots could not be refreshed.');
        },
        clearSnapshot() {
            this.selectedSnapshot = null;
        },
        cancelDialog() {
            this.showDialog = false
            this.snapshotName = '';
        }
    },
    watch: {
        selectedSnapshot(newSnap, oldSnap) {
            this.$emit('snapshotChanged', newSnap);
        },
    },
    emits: ['snapshotChanged', 'failed'],
    mounted() {
        const storageLoc = this.stateStorage == 'session' ? sessionStorage : localStorage;
        const initialSelection = storageLoc.getItem(SNAP_KEY_PREFIX + this.stateKey);
        if (!! initialSelection) {
	        this.reload()
	            .then((loaded) => {
	                // Once the snapshots have loaded, try to find the initialSelection
	                // bizId's snapshot during this initial mounting of the picker
	                if (loaded) {
	                    const selection = this.snapshots
	                        .find(snap => snap.bizId == initialSelection);
                            this.chooseSnapshot(selection);
	                }
	            });
		}
	}
}
</script>

<template>
    <Button
        type="button"
        :label="buttonLabel"
        :title="buttonTitle"
        :loading="loading"
        @click="toggle"
        aria-haspopup="true"
        aria-controls="overlay_tmenu"
    />
    <TieredMenu
        ref="menu"
        id="overlay_tmenu"
        :model="items"
        @before-show="beforeShow"
        popup
    >
    </TieredMenu>
    <Dialog
        :visible="showDialog"
        modal
        header="Enter the new Snapshot name"
        @update:visible="cancelDialog"
    >
        <div class="flex flex-column gap-2">
            <label for="snapName">Snapshot name</label>
            <InputText
                id="snapName"
                v-model="snapshotName"
            />
            <div class="flex flex-row gap-2">
                <Button
                    type="button"
                    label="Cancel"
                    severity="secondary"
                    @click="cancelDialog"
                />
                <Button
                    type="button"
                    label="Save"
                    @click="createSnapshot"
                    :disabled="disableCreateSubmit"
                />
            </div>
        </div>
    </Dialog>
</template>
<style>
/* What a snapshot filters, at the top of its menu: read, not chosen, so not dimmed as disabled items are */
.p-tieredmenu .skyve-vue-snapshot-criteria.p-disabled {
    opacity: 1;
}
.p-tieredmenu .skyve-vue-snapshot-criteria .p-menuitem-text {
    color: var(--text-color-secondary);
    font-size: 0.875rem;
    max-width: 28rem;
    white-space: normal;
}
</style>
