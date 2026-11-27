package modules.admin;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.TreeSet;
import java.util.function.BiPredicate;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.CORE;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.menu.Menu;
import org.skyve.metadata.module.menu.MenuGroup;
import org.skyve.metadata.module.menu.MenuItem;
import org.skyve.metadata.user.Role;
import org.skyve.metadata.user.UserAccess;

import modules.admin.domain.AdminDocument;
import modules.admin.domain.AdminQuery;
import modules.admin.domain.AdminRole;
import util.AbstractH2Test;

/**
 * Who may reach messages, read from the roles of every module (plan decision 29): only {@code admin.MessageAuditor}
 * reads the auditor's view and runs its actions and list models; no role has any privilege on the four message
 * documents; the audit log is read only, by auditors and security administrators; the channel list is read by both
 * and offers administrators no route to a message.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class MessageAuditPrivilegesH2Test extends AbstractH2Test {
	private static final String AUDITOR = AdminRole.MESSAGE_AUDITOR.roleName();
	private static final String SECURITY_ADMINISTRATOR = AdminRole.SECURITY_ADMINISTRATOR.roleName();
	private static final String SEARCH_MODEL = "MessageAuditSearchModel";
	private static final String THREAD_MODEL = "MessageAuditThreadModel";
	private static final String CHANNEL_MODEL = "MessageChannelListModel";
	private static final String UX_UI = "desktop";

	private boolean accessControl;

	@BeforeEach
	void switchAccessControlOn() {
		accessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = true;
	}

	@AfterEach
	void restoreAccessControl() {
		UtilImpl.ACCESS_CONTROL = accessControl;
	}

	@Test
	void noRoleOfAnyModuleHasAnyPrivilegeOnTheMessageDocuments() {
		List<Executable> assertions = new ArrayList<>();
		for (AdminDocument messageDocument : List.of(AdminDocument.MESSAGE, AdminDocument.MESSAGE_THREAD,
														AdminDocument.MESSAGE_THREAD_MEMBER, AdminDocument.MESSAGE_DELETION)) {
			Document document = messageDocument.toDocument();
			for (UserImpl user : everyRolesUser()) {
				assertions.add(() -> assertFalse(user.canAccessDocument(document), user.getName() + " on " + document.getName()));
			}
		}
		assertAll(assertions);
	}

	@Test
	void onlyAMessageAuditorReadsTheAuditViewAndRunsItsActions() {
		Document audit = AdminDocument.MESSAGE_AUDIT.toDocument();
		assertEquals(List.of("admin." + AUDITOR), rolesThat(UserImpl::canReadDocument, audit));
		assertEquals(List.of("admin." + AUDITOR), rolesThat((user, d) -> user.canExecuteAction(d, "Search"), audit));
		assertEquals(List.of("admin." + AUDITOR), rolesThat((user, d) -> user.canExecuteAction(d, "OpenThread"), audit));
		assertEquals(List.of(), rolesThat((user, d) -> user.canCreateDocument(d) || user.canUpdateDocument(d) || user.canDeleteDocument(d), audit));
	}

	@Test
	void theAuditLogIsReadOnlyAndReadByAuditorsAndSecurityAdministrators() {
		Document log = AdminDocument.MESSAGE_AUDIT_LOG.toDocument();
		assertEquals(List.of("admin." + AUDITOR, "admin." + SECURITY_ADMINISTRATOR), rolesThat(UserImpl::canReadDocument, log));
		assertEquals(List.of(), rolesThat((user, d) -> user.canCreateDocument(d) || user.canUpdateDocument(d) || user.canDeleteDocument(d), log));
	}

	@Test
	void theChannelListIsReadByAuditorsAndSecurityAdministratorsOnly() {
		Document channels = AdminDocument.MESSAGE_CHANNEL_LIST.toDocument();
		assertEquals(List.of("admin." + AUDITOR, "admin." + SECURITY_ADMINISTRATOR), rolesThat(UserImpl::canReadDocument, channels));
		assertEquals(List.of(), rolesThat((user, d) -> user.canCreateDocument(d) || user.canUpdateDocument(d) || user.canDeleteDocument(d), channels));
	}

	@Test
	void aSecurityAdministratorListsChannelsAndTheLogButReachesNoMessageModel() {
		UserImpl administrator = user(SECURITY_ADMINISTRATOR);

		assertAll(() -> assertFalse(administrator.canAccess(UserAccess.modelAggregate(AdminDocument.MESSAGE_AUDIT, SEARCH_MODEL), UX_UI)),
					() -> assertFalse(administrator.canAccess(UserAccess.modelAggregate(AdminDocument.MESSAGE_AUDIT, THREAD_MODEL), UX_UI)),
					() -> assertFalse(administrator.canAccess(UserAccess.singular(AdminDocument.MESSAGE_AUDIT), UX_UI)),
					() -> assertTrue(administrator.canAccess(UserAccess.modelAggregate(AdminDocument.MESSAGE_CHANNEL_LIST, CHANNEL_MODEL), UX_UI)),
					() -> assertTrue(administrator.canAccess(UserAccess.queryAggregate(AdminQuery.Q_MESSAGE_AUDIT_LOGS), UX_UI)),
					() -> assertEquals(List.of("admin.messageMenu.channels.displayName", "admin.messageMenu.messageAuditLog.displayName"),
										messageMenu(administrator)));
	}

	@Test
	void aMessageAuditorReachesTheAuditViewTheChannelsAndTheLog() {
		UserImpl auditor = user(AUDITOR);

		assertAll(() -> assertTrue(auditor.canAccess(UserAccess.modelAggregate(AdminDocument.MESSAGE_AUDIT, SEARCH_MODEL), UX_UI)),
					() -> assertTrue(auditor.canAccess(UserAccess.modelAggregate(AdminDocument.MESSAGE_AUDIT, THREAD_MODEL), UX_UI)),
					() -> assertTrue(auditor.canAccess(UserAccess.singular(AdminDocument.MESSAGE_AUDIT), UX_UI)),
					() -> assertTrue(auditor.canAccess(UserAccess.modelAggregate(AdminDocument.MESSAGE_CHANNEL_LIST, CHANNEL_MODEL), UX_UI)),
					() -> assertTrue(auditor.canAccess(UserAccess.queryAggregate(AdminQuery.Q_MESSAGE_AUDIT_LOGS), UX_UI)),
					() -> assertTrue(auditor.canReadDocument(AdminDocument.USER_PROXY.toDocument()), "the author and member pickers"),
					() -> assertEquals(List.of("admin.messageMenu.messageAudit.displayName",
												"admin.messageMenu.channels.displayName",
												"admin.messageMenu.messageAuditLog.displayName"),
										messageMenu(auditor)));
	}

	@Test
	void anOrdinaryUserReachesNoneOfIt() {
		UserImpl user = user(AdminRole.BASIC_USER.roleName());

		assertAll(() -> assertFalse(user.canAccess(UserAccess.modelAggregate(AdminDocument.MESSAGE_AUDIT, SEARCH_MODEL), UX_UI)),
					() -> assertFalse(user.canAccess(UserAccess.modelAggregate(AdminDocument.MESSAGE_CHANNEL_LIST, CHANNEL_MODEL), UX_UI)),
					() -> assertFalse(user.canAccess(UserAccess.queryAggregate(AdminQuery.Q_MESSAGE_AUDIT_LOGS), UX_UI)),
					() -> assertEquals(List.of(), messageMenu(user)));
	}

	/**
	 * The fully qualified names of the roles of every module whose user passes a test on a document, sorted.
	 */
	private static List<String> rolesThat(BiPredicate<UserImpl, Document> test, Document document) {
		return everyRolesUser().stream()
								.filter(user -> test.test(user, document))
								.map(UserImpl::getName)
								.collect(java.util.stream.Collectors.toCollection(TreeSet::new))
								.stream()
								.toList();
	}

	/**
	 * A user for each role of each of the customer's modules, named after the role.
	 */
	private static List<UserImpl> everyRolesUser() {
		Customer customer = CORE.getCustomer();
		List<UserImpl> result = new ArrayList<>();
		for (Module module : customer.getModules()) {
			for (Role role : module.getRoles()) {
				UserImpl user = new UserImpl();
				user.setCustomerName(CUSTOMER);
				String name = module.getName() + '.' + role.getName();
				user.setName(name);
				user.setId(name);
				user.addRole((RoleImpl) role);
				result.add(user);
			}
		}
		return result;
	}

	private static UserImpl user(String adminRoleName) {
		Module admin = CORE.getCustomer().getModule("admin");
		UserImpl result = new UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName("role-" + adminRoleName);
		result.setId("role-" + adminRoleName);
		result.addRole((RoleImpl) Objects.requireNonNull(admin.getRole(adminRoleName)));
		Objects.requireNonNull(ProvidedRepositoryFactory.get()).resetMenus(result);
		return result;
	}

	/**
	 * The names of the items of the admin menu's messages group the user sees, in order.
	 */
	private static List<String> messageMenu(UserImpl user) {
		List<String> result = new ArrayList<>();
		Menu menu = user.getModuleMenu("admin");
		if (menu != null) {
			for (MenuItem item : menu.getItems()) {
				if ((item instanceof MenuGroup group) && "admin.messageMenu.group.displayName".equals(group.getName())) {
					for (MenuItem child : group.getItems()) {
						result.add(child.getName());
					}
				}
			}
		}
		return result;
	}
}
