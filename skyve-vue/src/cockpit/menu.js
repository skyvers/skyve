import { nextTick, ref } from 'vue';

/**
 * A menu button's menu, as the panel's menus (the thread's menu, "Remind me again") share it: the menu button pattern.
 * Opened, focus goes to its first or last item. In the menu the arrow keys move (and wrap), Home and End go to the
 * ends, and Escape closes it, putting focus back on the button; keys handled there go no further, so a list around the
 * menu does not also move between its rows. Tab closes it and puts focus on the button first, so that Tab moves on
 * from there (and a sheet's Tab trap, which knows the button and not the items, keeps it inside). Focus leaving the
 * button and the menu (a click elsewhere, or Tab) closes it.
 *
 * button and menu are the template refs of the button and of the element with role "menu"; its items are the elements
 * whose role starts with "menuitem". Returns { expanded, items, open(last), close(refocus), toggle, keyMenu, focusOut }:
 * bind keyMenu to the menu's keydown and focusOut to the focusout of an element that holds both.
 */
export function useMenu(button, menu) {
	const expanded = ref(false);

	function items() {
		return [...(menu.value?.querySelectorAll('[role^="menuitem"]') ?? [])];
	}

	async function open(last) {
		expanded.value = true;
		await nextTick();
		items().at(last ? -1 : 0)?.focus();
	}

	function close(refocus) {
		expanded.value = false;
		if (refocus) {
			button.value?.focus();
		}
	}

	function toggle() {
		if (expanded.value) {
			close(true);
		}
		else {
			open(false);
		}
	}

	function keyMenu(event) {
		const all = items();
		const i = all.indexOf(document.activeElement);
		const to = { ArrowDown: i + 1, ArrowUp: i - 1, Home: 0, End: all.length - 1 }[event.key];
		if (to !== undefined) {
			event.preventDefault();
			event.stopPropagation();
			all[(to + all.length) % all.length].focus();
		}
		else if (event.key === 'Escape') {
			event.preventDefault();
			event.stopPropagation();
			close(true);
		}
		else if (event.key === 'Tab') {
			close(true);
		}
	}

	function focusOut(event) {
		if (!event.currentTarget.contains(event.relatedTarget)) {
			close(false);
		}
	}

	return { expanded, items, open, close, toggle, keyMenu, focusOut };
}
