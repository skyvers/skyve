package org.skyve.impl.persistence.hibernate;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;
import java.util.UUID;
import java.util.function.Consumer;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.module.menu.ListItem;
import org.skyve.impl.metadata.module.menu.MenuGroupImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.DocumentPrivilege;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;

import util.AbstractH2Test;

/**
 * Tests the rows that users of the test customer read of documents that differ between a module and the customer's
 * override of it: {@code test.OverrideCustomerOnly}, which only the override declares, and
 * {@code test.DeleteDuringPostDelete}, which the override leaves out; and of a module the customer does not have. The
 * user's menus must not decide it.
 */
@SuppressWarnings("static-method")
class CustomerDocumentScopesH2Test extends AbstractH2Test {
	private static final String TEST_CUSTOMER = "test";
	private static final String CUSTOMER_ONLY = "OverrideCustomerOnly";

	private User superUser;
	private Customer customer;
	private Module module;
	private String own;
	private String others;

	@BeforeEach
	void makeRows() {
		superUser = CORE.getPersistence().getUser();
		customer = Objects.requireNonNull(ProvidedRepositoryFactory.getNullSafe().getCustomer(TEST_CUSTOMER));
		module = customer.getModule("test");
		own = row("TEST_OverrideCustomerOnly", "alice");
		others = row("TEST_OverrideCustomerOnly", "bob");
	}

	@AfterEach
	void restoreTheUser() {
		AbstractPersistence.get().setUser(superUser);
	}

	// ======== a document that only the customer's override declares ========

	@Test
	void aUserWithNoMenuAndNoPrivilegeReadsNoRows() {
		newSession(user());

		assertEquals(Set.of(), customerOnly());
	}

	@Test
	void aUserWithNoMenuAndAPrivilegeReadsTheRowsInItsScope() {
		UserImpl alice = user();
		giveUserScope(alice);
		newSession(alice);

		assertEquals(Set.of(own), customerOnly());
	}

	@Test
	void aUserWithAMenuAndAPrivilegeReadsTheRowsInItsScope() {
		UserImpl alice = user();
		giveUserScope(alice);
		giveMenu(alice);
		newSession(alice);

		assertEquals(Set.of(own), customerOnly());
	}

	@Test
	void aUserWithNoMenuReadsNoRowsAfterAnElevation() {
		newSession(user());
		Set<String> elevated = new TreeSet<>();

		CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.global, (Consumer<Persistence>) p -> elevated.addAll(customerOnly()));

		assertEquals(Set.of(own, others), elevated);
		assertEquals(Set.of(), customerOnly());
	}

	@Test
	void anElevationToNoScopeReadsNoRowsForAUserWithNoMenu() {
		newSession(user());
		Set<String> elevated = new TreeSet<>();

		CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.none, (Consumer<Persistence>) p -> elevated.addAll(customerOnly()));

		assertEquals(Set.of(), elevated);
	}

	// ======== a document that the customer's override leaves out, and so reads with no metadata ========

	@Test
	void aUserWithNoMenuReadsNoRowsOfADocumentTheOverrideLeavesOut() {
		row("TEST_DeleteDuringPostDelete", "bob");
		newSession(user());

		assertEquals(0, removed());
	}

	@Test
	void aUserWithAMenuReadsNoRowsOfADocumentTheOverrideLeavesOut() {
		row("TEST_DeleteDuringPostDelete", "bob");
		UserImpl alice = user();
		giveMenu(alice);
		newSession(alice);

		assertEquals(0, removed());
	}

	@Test
	void aUserReadsNoRowsOfADocumentTheOverrideTakesFromAnotherModuleByTheSameName() {
		row("TEST_DeleteDuringPostDelete", "bob");

		refer(module, "DeleteDuringPostDelete", AppConstants.ADMIN_MODULE_NAME, () -> {
			newSession(user());

			assertEquals(0, removed());
		});
	}

	// ======== a customer's own document that another module refers to ========

	@Test
	void aUserWithAMenuInAModuleThatRefersToTheDocumentReadsTheRowsInItsScope() {
		Module admin = customer.getModule(AppConstants.ADMIN_MODULE_NAME);

		refer(admin, CUSTOMER_ONLY, "test", () -> {
			UserImpl alice = user();
			giveUserScope(alice);
			giveMenu(alice, admin);
			newSession(alice);

			assertEquals(Set.of(AppConstants.ADMIN_MODULE_NAME), alice.getAccessibleModuleNames());
			assertEquals(Set.of(own), read(AppConstants.ADMIN_MODULE_NAME));
		});
	}

	// ======== a module the customer does not have, and users whose menus never mattered ========

	@Test
	void aUserReadsNoRowsOfAModuleTheCustomerDoesNotHave() {
		row("WHO_Office", "bob");
		assertFalse(((CustomerImpl) customer).getModuleEntries().containsKey("whosin"));

		newSession(user());

		assertEquals(0, rows("whosinOffice"));
	}

	/** Jobs run as super users too. */
	@Test
	void aSuperUserReadsTheCustomersRows() {
		row("TEST_DeleteDuringPostDelete", "bob");
		SuperUser user = new SuperUser(user());
		newSession(user);

		assertEquals(Set.of(own, others), customerOnly());
		assertEquals(1, removed());
	}

	@Test
	void aSuperUserOfAnotherCustomerReadsNoneOfTheCustomersRows() {
		row("TEST_DeleteDuringPostDelete", "bob");
		newSession(superUser);

		assertEquals(0, removed());
	}

	/** Makes a user of the test customer with no role and no menu. */
	private static UserImpl user() {
		UserImpl result = new UserImpl();
		result.setCustomerName(TEST_CUSTOMER);
		result.setName("alice");
		result.setId("alice");
		assertTrue(result.getAccessibleModuleNames().isEmpty());
		return result;
	}

	/** Gives the user the customer's own document in user scope. */
	private void giveUserScope(UserImpl user) {
		DocumentPrivilege privilege = new DocumentPrivilege();
		privilege.setName(CUSTOMER_ONLY);
		privilege.setPermission(DocumentPermission.CRUDU);
		RoleImpl role = new RoleImpl();
		role.setName("CustomerOnlyUser");
		role.setOwningModule(module);
		role.getPrivileges().add(privilege);
		user.addRole(role);
	}

	/** Gives the user a menu item in the module. */
	private void giveMenu(UserImpl user) {
		giveMenu(user, module);
	}

	/** Gives the user a menu item in a module. */
	private static void giveMenu(UserImpl user, Module module) {
		MenuGroupImpl menu = new MenuGroupImpl();
		menu.getItems().add(new ListItem());
		user.putModuleMenu(module, menu);
		assertFalse(user.getAccessibleModuleNames().isEmpty());
	}

	/** Does something while a module refers to another module's document, as no module of the test customer does. */
	private static void refer(Module module, String documentName, String owningModuleName, Runnable doing) {
		Map<String, DocumentRef> refs = module.getDocumentRefs();
		DocumentRef original = refs.get(documentName);
		DocumentRef ref = new DocumentRef();
		ref.setOwningModuleName(owningModuleName);
		ref.setReferencedModuleName(owningModuleName);
		refs.put(documentName, ref);
		try {
			doing.run();
		}
		finally {
			if (original == null) {
				refs.remove(documentName);
			}
			else {
				refs.put(documentName, original);
			}
		}
	}

	/** Sets the user on the thread's persistence with no filter left on it, as a new one has. */
	@SuppressWarnings("resource") // the persistence owns the session, and the session factory is the application's
	private static void newSession(User user) {
		org.hibernate.Session session = ((AbstractHibernatePersistence) AbstractPersistence.get()).getSession();
		for (Object name : session.getSessionFactory().getDefinedFilterNames()) {
			session.disableFilter((String) name);
		}
		AbstractPersistence.get().setUser(user);
	}

	/** Inserts a row of the test customer's and returns its bizId. */
	private static String row(String table, String userId) {
		String result = UUID.randomUUID().toString();
		CORE.getPersistence().newSQL("insert into " + table + " (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizUserId) " +
										"values (:id, 0, '20200101000000000x', 'k', :customer, :user)")
								.putParameter("id", result, false)
								.putParameter("customer", TEST_CUSTOMER, false)
								.putParameter("user", userId, false)
								.execute();
		return result;
	}

	/** Returns the bizIds of the customer's own document that the persistence's user reads. */
	private static Set<String> customerOnly() {
		return read("test");
	}

	/** Returns the bizIds of the customer's own document that the persistence's user reads through a module. */
	private static Set<String> read(String moduleName) {
		Set<String> result = new TreeSet<>();
		for (Bean bean : CORE.getPersistence().newDocumentQuery(moduleName, CUSTOMER_ONLY).<PersistentBean>beanResults()) {
			result.add(bean.getBizId());
		}
		return result;
	}

	/** Counts the rows of the document that the override leaves out, which has no metadata for the customer. */
	private static int removed() {
		return rows("testDeleteDuringPostDelete");
	}

	/** Counts the rows of a Hibernate entity that the persistence's user reads. */
	@SuppressWarnings("resource") // the persistence owns the session
	private static int rows(String entityName) {
		return ((AbstractHibernatePersistence) AbstractPersistence.get()).getSession()
					.createQuery("select bean.bizId from " + entityName + " as bean").list().size();
	}
}
