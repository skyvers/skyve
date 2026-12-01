package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.Objects;
import java.util.UUID;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.cockpit.Cockpit;
import org.skyve.cockpit.InboxLink;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.util.UtilImpl;

import util.AbstractH2Test;

/**
 * Tests {@link Cockpit#canOpen} against the harness's metadata and a real {@code admin.BasicUser} user, as an inbox
 * provider calls it: with the thread's persistence, and no request.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class CockpitCanOpenH2Test extends AbstractH2Test {
	private boolean accessControl;
	private UserImpl user;

	@BeforeEach
	void makeUser() {
		accessControl = UtilImpl.ACCESS_CONTROL;
		user = new UserImpl();
		user.setCustomerName(CUSTOMER);
		user.setName("basic");
		user.setId(UUID.randomUUID().toString());
		user.addRole((RoleImpl) Objects.requireNonNull(CORE.getCustomer().getModule("admin").getRole("BasicUser")));
		Objects.requireNonNull(ProvidedRepositoryFactory.get()).resetMenus(user);
	}

	@AfterEach
	void restoreAccessControl() {
		UtilImpl.ACCESS_CONTROL = accessControl;
	}

	@Test
	void whatSomeUxUiOpensCanBeOpenedAndWhatNoneOpensCannot() {
		UtilImpl.ACCESS_CONTROL = true;

		// the tags are in the desktop's menu alone, the reports in the external and tablet ones alone
		assertAll(() -> assertTrue(canOpen(InboxLink.edit("admin", "Tag", "any"))),
					() -> assertTrue(canOpen(InboxLink.query("admin", "qTags"))),
					() -> assertTrue(canOpen(InboxLink.list("admin", "Tag")), "the menu item's access is to the default query"),
					() -> assertTrue(canOpen(InboxLink.query("admin", "qEnabledReports"))),
					// permission to read it, and no menu item
					() -> assertFalse(canOpen(InboxLink.edit("admin", "Configuration", "any"))),
					() -> assertFalse(canOpen(InboxLink.list("admin", "DataGroup"))));
	}

	@Test
	void withAccessControlOffTheDocumentsPermissionAloneDecides() {
		UtilImpl.ACCESS_CONTROL = false;

		assertAll(() -> assertTrue(canOpen(InboxLink.edit("admin", "Configuration", "any"))),
					() -> assertTrue(canOpen(InboxLink.list("admin", "Contact"))),
					() -> assertFalse(canOpen(InboxLink.edit("admin", "DataGroup", "any"))),
					() -> assertFalse(canOpen(InboxLink.list("admin", "DataGroup"))));
	}

	@Test
	void aLinkThatIsNotValidCannotBeOpened() {
		UtilImpl.ACCESS_CONTROL = false;

		assertAll(() -> assertFalse(canOpen(InboxLink.edit("nosuch", "Tag", "any"))),
					() -> assertFalse(canOpen(InboxLink.edit("admin", "NoSuch", "any"))),
					() -> assertFalse(canOpen(InboxLink.edit("admin", "Tag", "not an id"))),
					() -> assertFalse(canOpen(InboxLink.query("admin", "qNoSuch"))),
					() -> assertFalse(canOpen(InboxLink.list("admin", "ChangePassword")), "a transient document has no list"));
	}

	private boolean canOpen(InboxLink link) {
		return EXT.getCockpit().canOpen(user, link);
	}
}
