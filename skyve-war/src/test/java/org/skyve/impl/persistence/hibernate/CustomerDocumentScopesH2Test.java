package org.skyve.impl.persistence.hibernate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.lang.reflect.Method;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;
import java.util.UUID;
import java.util.function.Consumer;
import java.util.function.Function;

import org.hibernate.HibernateException;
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
import org.skyve.impl.metadata.repository.DefaultRepository;
import org.skyve.impl.metadata.repository.LocalDataStoreRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.document.DocumentMetaData;
import org.skyve.impl.metadata.user.DocumentPrivilege;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Dynamic;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.model.Persistent;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;

import util.AbstractH2Test;

/**
 * Tests the rows that users of the test customer read of documents that differ between a module and the customer's
 * override of it: {@code test.OverrideCustomerOnly}, which only the override declares, and
 * {@code test.DeleteDuringPostDelete}, which the override leaves out; {@code test.OverrideLinkTarget}, of which the tests
 * put an override into the repository; and of a module the customer does not have. The user's menus must not decide it.
 */
@SuppressWarnings("static-method")
class CustomerDocumentScopesH2Test extends AbstractH2Test {
	private static final String TEST_CUSTOMER = "test";
	private static final String CUSTOMER_ONLY = "OverrideCustomerOnly";
	private static final String MAPPED_BASE = "OverrideMappedBase";

	private ProvidedRepository original;
	private OverridingRepository repository;
	private User superUser;
	private Customer customer;
	private Module module;
	private String own;
	private String others;

	@BeforeEach
	void makeRows() {
		original = ProvidedRepositoryFactory.getNullSafe();
		repository = new OverridingRepository();
		DefaultRepository chain = new DefaultRepository();
		chain.removeDelegate(1);
		chain.addDelegate(repository);
		ProvidedRepositoryFactory.set(chain);

		superUser = CORE.getPersistence().getUser();
		customer = Objects.requireNonNull(ProvidedRepositoryFactory.getNullSafe().getCustomer(TEST_CUSTOMER));
		module = customer.getModule("test");
		own = row("TEST_OverrideCustomerOnly", "alice");
		others = row("TEST_OverrideCustomerOnly", "bob");
	}

	@AfterEach
	void restore() {
		ProvidedRepositoryFactory.set(original);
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

	// ======== a document that the customer's override leaves out, whose entity BizQL still reads ========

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

	@Test
	void anElevationToNoScopeReadsNoRowsOfADocumentTheOverrideLeavesOut() {
		row("TEST_DeleteDuringPostDelete", "bob");
		newSession(new SuperUser(user()));

		assertEquals(0, elevatedRemoved(DocumentPermissionScope.none));
		assertEquals(1, removed(), "a super user's own scope");
	}

	@Test
	void anElevationReadsTheRowsOfADocumentTheOverrideLeavesOutAndTheUserNoneAfterwards() {
		row("TEST_DeleteDuringPostDelete", "bob");
		newSession(user());

		assertEquals(1, elevatedRemoved(DocumentPermissionScope.customer));
		assertEquals(0, removed());
	}

	// ======== a document that the customer's override makes transient or dynamic, whose vanilla entity stays mapped ========

	@Test
	void aUserReadsNoRowsOfADocumentTheOverrideMakesTransient() {
		rowOfAnotherCustomer();
		overrideLinkTarget(document -> document.setPersistent(null));

		newSession(user());

		assertNoLinkTargets();
	}

	@Test
	void aUserReadsNoRowsOfADocumentTheOverrideMakesDynamic() {
		rowOfAnotherCustomer();
		overrideLinkTarget(document -> document.setDynamic(new Dynamic()));

		newSession(user());

		assertNoLinkTargets();
	}

	@Test
	void aUserWithAMenuReadsNoRowsOfADocumentTheOverrideMakesTransient() {
		rowOfAnotherCustomer();
		overrideLinkTarget(document -> document.setPersistent(null));
		UserImpl alice = user();
		giveMenu(alice);

		newSession(alice);

		assertNoLinkTargets();
	}

	@Test
	void aSuperUserReadsNoRowsOfAnotherCustomersOfADocumentTheOverrideMakesTransient() {
		rowOfAnotherCustomer();
		overrideLinkTarget(document -> document.setPersistent(null));

		newSession(new SuperUser(user()));

		assertNoLinkTargets();
	}

	// ======== a document that the customer's override makes extend another ========

	/** The document's entity is the vanilla one, at the top of its own hierarchy, whatever the override makes it extend. */
	@Test
	void aDocumentThatTheOverrideMakesExtendAnotherKeepsItsOwnFilters() throws Exception {
		rowOfAnotherCustomer();
		Document extending = overrideLinkTarget(document -> {
			Extends inherits = new Extends();
			inherits.setDocumentName(CUSTOMER_ONLY);
			document.setExtends(inherits);
		});
		newSession(user());
		assertNoLinkTargets();

		setFilters(extending, DocumentPermissionScope.global);

		assertEquals(1, rows("OverrideLinkTarget"));
		assertEquals(Set.of(), customerOnly(), "the filters of the document it extends are another entity's");
	}

	// ======== a document that extends a mapped one that the customer's override makes persistent ========

	@Test
	void aUserReadsNoRowsOfADocumentThatExtendsOneTheOverrideMakesPersistent() {
		overrideMappedBase();
		row("TEST_OverrideMappedSub", "bob", "test2");

		newSession(globalOnTheMappedBase(user()));

		assertNoMappedSubs();
	}

	@Test
	void aUserWithAMenuReadsNoRowsOfADocumentThatExtendsOneTheOverrideMakesPersistent() {
		overrideMappedBase();
		row("TEST_OverrideMappedSub", "bob", "test2");
		UserImpl alice = globalOnTheMappedBase(user());
		giveMenu(alice);

		newSession(alice);

		assertNoMappedSubs();
	}

	@Test
	void aSuperUserReadsNoRowsOfAnotherCustomersOfADocumentThatExtendsOneTheOverrideMakesPersistent() {
		overrideMappedBase();
		row("TEST_OverrideMappedSub", "bob", "test2");

		newSession(new SuperUser(user()) {
			private static final long serialVersionUID = 1L;

			@Override
			public DocumentPermissionScope getScope(String moduleName, String documentName) {
				return MAPPED_BASE.equals(documentName) ? DocumentPermissionScope.global : super.getScope(moduleName, documentName);
			}
		});

		assertNoMappedSubs();
	}

	// ======== a document of the customer's that nothing declares any more, whose entity stays mapped ========

	@Test
	void aUserReadsNoRowsOfADocumentThatIsNoLongerDeclared() {
		module.getDocumentRefs().remove(CUSTOMER_ONLY);

		newSession(user());

		assertEquals(0, rows(CUSTOMER_ONLY));
	}

	@Test
	void aSuperUserReadsNoRowsOfADocumentThatIsNoLongerDeclared() {
		module.getDocumentRefs().remove(CUSTOMER_ONLY);

		newSession(new SuperUser(user()));

		assertEquals(0, rows(CUSTOMER_ONLY));
	}

	@Test
	void anElevationReadsNoRowsOfADocumentThatIsNoLongerDeclared() {
		module.getDocumentRefs().remove(CUSTOMER_ONLY);
		newSession(user());
		Function<Persistence, Integer> read = p -> Integer.valueOf(rows(CUSTOMER_ONLY));

		assertEquals(0, CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.global, read).intValue());
	}

	/** A check that set its filters puts back no rows. */
	@Test
	void aCheckOfADocumentThatIsNoLongerDeclaredLeavesNoRows() throws Exception {
		Document document = module.getDocument(customer, CUSTOMER_ONLY);
		module.getDocumentRefs().remove(CUSTOMER_ONLY);
		newSession(user());

		setFilters(document, DocumentPermissionScope.global);
		assertEquals(2, rows(CUSTOMER_ONLY));
		Method resetFilters = AbstractHibernatePersistence.class.getDeclaredMethod("resetFilters", Document.class);
		resetFilters.setAccessible(true);
		resetFilters.invoke(AbstractPersistence.get(), document);

		assertEquals(0, rows(CUSTOMER_ONLY));
	}

	// ======== a document that is not mapped ========

	@Test
	void aPersistentDocumentThatIsNotMappedIsReported() {
		overrideMappedBase();
		UserImpl alice = user();

		HibernateException e = assertThrows(HibernateException.class, () -> newSession(alice));

		assertEquals("No such filter configured [testOverrideMappedBaseNoneFilter]", e.getMessage());
	}

	@Test
	void aDocumentThatIsNotMappedAndNeedNotBeIsNotReported() {
		override(MAPPED_BASE, document -> {
			document.setPersistent(persistent("TEST_OverrideMappedBase"));
			document.setDynamic(new Dynamic());
		});
		UserImpl alice = user();

		assertDoesNotThrow(() -> newSession(alice));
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

		assertEquals(0, rows("whosin", "Office"));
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
		return row(table, userId, TEST_CUSTOMER);
	}

	/** Inserts a row of a customer's and returns its bizId. */
	private static String row(String table, String userId, String customerName) {
		String result = UUID.randomUUID().toString();
		CORE.getPersistence().newSQL("insert into " + table + " (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizUserId) " +
										"values (:id, 0, '20200101000000000x', 'k', :customer, :user)")
								.putParameter("id", result, false)
								.putParameter("customer", customerName, false)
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

	/** Sets the filters of a document as a check does. */
	private static void setFilters(Document document, DocumentPermissionScope scope) throws Exception {
		Method setFilters = AbstractHibernatePersistence.class.getDeclaredMethod("setFilters", Document.class, DocumentPermissionScope.class);
		setFilters.setAccessible(true);
		setFilters.invoke(AbstractPersistence.get(), document, scope);
	}

	/** Inserts a row of another customer's of the document that the tests override. */
	private static void rowOfAnotherCustomer() {
		row("TEST_OverrideLinkTarget", "bob", "test2");
	}

	/** Puts an override of the document that the customer has none of into the repository, and returns it. */
	private Document overrideLinkTarget(Consumer<DocumentMetaData> change) {
		return override("OverrideLinkTarget", change);
	}

	/** Puts an override of the mapped document into the repository that makes it persistent, though it is not mapped. */
	private void overrideMappedBase() {
		override(MAPPED_BASE, document -> document.setPersistent(persistent("TEST_OverrideMappedBase")));
	}

	/** Puts an override of a vanilla document of the module's into the repository for the test customer, and returns it. */
	private Document override(String documentName, Consumer<DocumentMetaData> change) {
		DocumentMetaData document = XMLMetaData.unmarshalDocumentFile(repository.path() + "modules/test/" + documentName + '/' + documentName + ".xml");
		change.accept(document);
		return repository.putDocument(customer, module, document);
	}

	private static Persistent persistent(String name) {
		Persistent result = new Persistent();
		result.setName(name);
		return result;
	}

	/** Gives a user the mapped document in global scope, for which nothing that needs its mapping is applied. */
	private static UserImpl globalOnTheMappedBase(UserImpl user) {
		UserImpl result = new UserImpl() {
			private static final long serialVersionUID = 1L;

			@Override
			public DocumentPermissionScope getScope(String moduleName, String documentName) {
				return MAPPED_BASE.equals(documentName) ? DocumentPermissionScope.global : super.getScope(moduleName, documentName);
			}
		};
		result.setCustomerName(user.getCustomerName());
		result.setName(user.getName());
		result.setId(user.getId());
		return result;
	}

	/** Asserts that the persistence's user reads no row of the document that extends the mapped one, however they query it. */
	private static void assertNoMappedSubs() {
		Persistence p = CORE.getPersistence();
		assertAll(() -> assertEquals(0, rows("OverrideMappedSub"), "BizQL"),
					() -> assertEquals(0, p.newDocumentQuery("test", "OverrideMappedSub").<PersistentBean>beanResults().size(), "document query"));
	}

	/** Asserts that the persistence's user reads no row of the document that the tests override, however they query it. */
	private static void assertNoLinkTargets() {
		Persistence p = CORE.getPersistence();
		assertAll(() -> assertEquals(0, rows("OverrideLinkTarget"), "BizQL"),
					() -> assertEquals(0, p.newDocumentQuery("test", "OverrideLinkTarget").<PersistentBean>beanResults().size(), "document query"));
	}

	/** Counts the rows of the document that the override leaves out that an elevation to the scope reads. */
	private static int elevatedRemoved(DocumentPermissionScope scope) {
		Function<Persistence, Integer> read = p -> Integer.valueOf(removed());
		return CORE.getPersistence().withDocumentPermissionScopes(scope, read).intValue();
	}

	/** Counts the rows of the document that the override leaves out that the persistence's user reads. */
	private static int removed() {
		return rows("DeleteDuringPostDelete");
	}

	/** Counts the rows of a document of the test module that the persistence's user reads with BizQL, which looks up no metadata. */
	private static int rows(String documentName) {
		return rows("test", documentName);
	}

	/** Counts the rows of a document that the persistence's user reads with BizQL, which looks up no metadata. */
	private static int rows(String moduleName, String documentName) {
		return CORE.getPersistence().newBizQL("select bean.bizId from {" + moduleName + '.' + documentName + "} as bean")
									.scalarResults(String.class).size();
	}

	/** The application's repository, of this test only. */
	private static final class OverridingRepository extends LocalDataStoreRepository {
		private String path() {
			return absolutePath;
		}
	}
}
