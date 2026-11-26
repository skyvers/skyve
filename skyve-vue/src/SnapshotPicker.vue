<script>
import { defineAsyncComponent } from 'vue';
import { PrimeIcons } from 'primevue/api';
import { SnapshotError, SnapshotService } from '@/service/SnapshotService';
import Button from 'primevue/button';
import TieredMenu from 'primevue/tieredmenu';
import { SNAP_KEY_PREFIX } from './support/Util';

const LABEL_CUTOFF = 45;

function truncateLabel(label) {
    if (label.length < LABEL_CUTOFF) {
        return label;
    }

    return label.substring(0, LABEL_CUTOFF) + '…';
}

export default {
    // The new snapshot dialog is loaded when it is first shown, as is the grid's error dialog (see ListGrid.vue). No
    // CSS here: see the rule in vite.config.js. Button and InputText are registered on the app (see listgrid.js).
    components: {
        Dialog: defineAsyncComponent(() => import('primevue/dialog')),
        TieredMenu
    },
    props: {
        documentQuery: String,
        snapshotState: Object,
        stateStorage: String,
        stateKey: String
    },
    data() {
        return {
            snapshots: [],
            selectedSnapshot: null,
            showDialog: false,
            // The dialog is rendered (and so loaded) from its first showing on
            dialogShown: false,
			loading: false,
            snapshotName: ''
        };
    },
    computed: {
        buttonLabel() {
            const label = this.selectedSnapshot?.name ?? 'None'
            return 'Snapshot: ' + truncateLabel(label);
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
                            // If smartClientCriteria is defined on the snapshot then update is disabled
                            disabled: !! currSnap.snapshot?.smartClientCriteria,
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
                        items: [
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
        toggle(event) {
            this.$refs.menu.toggle(event);
        },
        beforeShow(event) {
			this.reload();
        },
        /**
         * Load the snapshots. On a failure the list is left as it was and the failure is shown (see failed()).
         *
         * @returns {Promise<Boolean>} whether the snapshots were loaded
         */
        async reload() {
			this.loading = true;
            try {
                const queryObj = { documentQuery: this.documentQuery };
                this.snapshots = await SnapshotService.getSnapshots(queryObj);
                return true;
            }
            catch (err) {
                this.failed(err);
                return false;
            }
			finally {
				this.loading = false;
			}
        },
        /**
         * Show a failed snapshot call to the user, in the grid's error dialog (the failed event), as plain text.
         *
         * @param {Error} err the failure; a SnapshotError's message is for the user
         */
        failed(err) {
            console.warn('Snapshot call failed', err);
            this.$emit('failed', (err instanceof SnapshotError) ? err.message : 'The snapshot operation was unsuccessful.');
        },
        chooseSnapshot(snapshot) {
            this.selectedSnapshot = snapshot ?? null;
        },
        confirmCreate() {
            this.dialogShown = true;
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
                // nothing is selected
                this.failed(err);
                return null;
            }

            if (!await this.reload()) {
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
            await this.reload();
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
            await this.reload();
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
    <Dialog v-if="dialogShown"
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
<style scoped></style>