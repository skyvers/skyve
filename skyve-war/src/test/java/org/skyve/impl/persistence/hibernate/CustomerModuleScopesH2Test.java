package org.skyve.impl.persistence.hibernate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assumptions.abort;
import static org.skyve.impl.persistence.hibernate.DocumentFilterChecks.check;
import static org.skyve.impl.persistence.hibernate.DocumentFilterChecks.checksOf;
import static org.skyve.impl.persistence.hibernate.DocumentFilterChecks.clearFilters;
import static org.skyve.impl.persistence.hibernate.DocumentFilterChecks.newSession;
import static org.skyve.impl.persistence.hibernate.DocumentFilterChecks.user;

import java.io.File;
import java.io.IOException;
import java.lang.reflect.Field;
import java.net.URISyntaxException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;
import java.util.UUID;
import java.util.function.Function;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.ReferentialConstraintViolationException;
import org.skyve.domain.messages.UniqueConstraintViolationException;
import org.skyve.impl.metadata.repository.DefaultRepository;
import org.skyve.impl.metadata.repository.LocalDesignRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;

import customers.acme.modules.crm.domain.Lead;
import modules.test.domain.OverrideLinkTarget;
import util.AbstractH2Test;

/**
 * Tests the rows of a module that only a customer has, and so has no vanilla version, and the filters of every entity, over
 * the application's own metadata and two fixture customers in {@code src/test/resources/customers}. Each has a module of its
 * own, {@code crm}, and an entity of its own for {@code test.OverrideLinkTarget}. The name of {@code acme} begins with no
 * module's and that of {@code testco} with the test module's, as a customer's name must make no difference.
 *
 * <p>The domain generator does not make the class of {@code crm.Lead}, or always its mapping, so both are the fixture's own.
 * The session factory is made again from a tree with the fixtures before the first test, and from the application's after
 * the last.
 */
@SuppressWarnings("static-method")
class CustomerModuleScopesH2Test extends AbstractH2Test {
	private static final List<String> FIXTURES = List.of("acme", "testco");
	private static final String ALICE = "alice";

	@TempDir
	private static Path temp;

	private static String realPath;

	private User superUser;

	/** Reads the metadata of the tree, and makes the session factory from it the first time. */
	@BeforeEach
	void useTheTree() throws Exception {
		superUser = CORE.getPersistence().getUser();
		boolean first = (realPath == null);
		if (first) {
			realPath = Objects.requireNonNull(UtilImpl.getAbsoluteBasePath());
			makeTheTree(Path.of(realPath));
		}
		read(temp.toString() + '/');
		if (first) {
			remakeTheSessionFactory();
		}
	}

	/** Reads the application's own metadata again. */
	@AfterEach
	void useTheApplications() throws Exception {
		read(realPath);
		AbstractPersistence.get().setUser(superUser);
	}

	@AfterAll
	static void restoreTheSessionFactory() {
		if (realPath != null) {
			remakeTheSessionFactory();
			AbstractPersistence.get().commit(true);
			realPath = null;
		}
	}

	// ======== the filters ========

	@Test
	void everyCustomersUsersHaveTheFiltersOfTheirScopes() {
		List<Executable> checks = new ArrayList<>();
		for (String customerName : List.of("acme", "testco", "test", "demo", "bizhub")) {
			checks.addAll(checksOf(customerName));
		}
		assertAll(checks);
	}

	@Test
	void theUsersOfASingleCustomerHaveTheFiltersOfTheirScopes() {
		UtilImpl.CUSTOMER = "acme";
		try {
			assertAll(checksOf("acme"));
		}
		finally {
			UtilImpl.CUSTOMER = null;
		}
	}

	@Test
	void aUserSetAfterAnotherHasTheFiltersOfTheirOwnScopes() {
		List<String> customerNames = List.of("acme", "testco", "test", "demo");
		for (String first : customerNames) {
			for (String second : customerNames) {
				newSession(user(first));
				User user = user(second);
				AbstractPersistence.get().setUser(user);
				check(second + " after " + first, user, user::getScope);
			}
		}
	}

	// ======== the rows of a module that only the customer has ========

	@Test
	void aUserReadsTheRowsInTheScopeOfTheirPrivilege() {
		for (String customerName : FIXTURES) {
			String alices = row(customerName, customerName, ALICE, "group");
			String groups = row(customerName, customerName, "bob", "group");
			String others = row(customerName, customerName, "bob", null);
			String anothers = row(customerName, "bizhub", ALICE, "group");

			assertRows(customerName, DocumentPermissionScope.none, Set.of());
			assertRows(customerName, DocumentPermissionScope.user, Set.of(alices));
			assertRows(customerName, DocumentPermissionScope.dataGroup, Set.of(alices, groups));
			assertRows(customerName, DocumentPermissionScope.customer, Set.of(alices, groups, others));
			assertRows(customerName, DocumentPermissionScope.global, Set.of(alices, groups, others, anothers));
		}
	}

	@Test
	void aSuperUserReadsTheCustomersRows() {
		for (String customerName : FIXTURES) {
			String alices = row(customerName, customerName, ALICE, null);
			row(customerName, "bizhub", ALICE, null);

			newSession(new SuperUser(scoped(customerName, DocumentPermissionScope.none, null)));

			assertLeads(customerName + " super user", Set.of(alices));
		}
	}

	@Test
	void anElevationReadsTheRowsInItsScopeAndTheUserTheirOwnAfterwards() {
		for (String customerName : FIXTURES) {
			String alices = row(customerName, customerName, ALICE, null);
			String anothers = row(customerName, "bizhub", ALICE, null);
			newSession(scoped(customerName, DocumentPermissionScope.none, null));
			Function<Persistence, Set<String>> read = p -> leads();

			assertEquals(Set.of(alices, anothers), CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.global, read), customerName);
			assertEquals(Set.of(alices), CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, read), customerName);
			assertEquals(Set.of(), CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.none, read), customerName);
			assertLeads(customerName + " afterwards", Set.of());
		}
	}

	@Test
	void aUserOfAnotherCustomerReadsNoneOfTheRows() {
		for (String customerName : FIXTURES) {
			row(customerName, customerName, ALICE, null);
			row(customerName, "bizhub", ALICE, null);

			newSession(new SuperUser(scoped("bizhub", DocumentPermissionScope.global, null)));

			assertEquals(List.of(), hql("select bean.bizId from " + customerName + "crmLead as bean"), customerName);
		}
	}

	/** The domain generator does not map all of a module that only a customer has. */
	@Test
	void aPersistentDocumentOfTheModuleThatIsNotMappedIsNotReported() {
		UserImpl alice = user("acme");
		Customer acme = alice.getCustomer();
		assertTrue(acme.getModule("crm").getDocument(acme, "Draft").isPersistable());

		assertDoesNotThrow(() -> newSession(alice));
	}

	// ======== saving and deleting ========

	@Test
	void aSaveAndItsUniqueCheckLeaveTheFiltersOfTheUsersScopes() {
		row("acme", "acme", "bob", null);
		User user = scoped("acme", DocumentPermissionScope.user, null);
		newSession(user);
		Persistence p = CORE.getPersistence();

		Lead saved = p.save(lead(user, "free"));
		check("after a save", user, user::getScope);
		Lead taken = lead(user, "taken");
		assertThrows(UniqueConstraintViolationException.class, () -> p.save(taken));
		check("after a violation", user, user::getScope);

		assertLeads("after the saves", Set.of(saved.getBizId()));
	}

	@Test
	void aDeleteOfABeanThatTheModuleRefersToIsRefusedAndLeavesTheFiltersOfTheUsersScopes() {
		User user = scoped("acme", DocumentPermissionScope.none, null);
		newSession(user);
		Persistence p = CORE.getPersistence();
		OverrideLinkTarget target = OverrideLinkTarget.newInstance();
		target.setText("target");
		OverrideLinkTarget saved = p.save(target);
		Lead lead = lead(user, "refers");
		lead.setTarget(saved);
		p.save(lead);

		assertThrows(ReferentialConstraintViolationException.class, () -> p.delete(saved));

		check("after a refused delete", user, user::getScope);
		assertLeads("after a refused delete", Set.of());
	}

	// ======== failing closed ========

	@Test
	void aUserWhoseCustomerCannotBeGotReadsNoRows() {
		row("acme", "acme", ALICE, null);
		UserImpl unknown = scoped("nobody", DocumentPermissionScope.global, null);
		clearFilters();
		AbstractPersistence persistence = AbstractPersistence.get();

		assertThrows(MetaDataException.class, () -> persistence.setUser(unknown));

		assertEquals(List.of(), hql("select bean.bizId from acmecrmLead as bean"));
		assertEquals(List.of(), hql("select bean.bizId from adminContact as bean"));
	}

	@Test
	void anEvictionIsRefusedWhenTheCustomersOwnModuleHasGoneAndAUserReadsTheirOwnRows() throws IOException {
		String alices = row("acme", "acme", ALICE, null);
		row("acme", "acme", "bob", null);
		newSession(scoped("acme", DocumentPermissionScope.user, null));
		LocalDesignRepository repository = new LocalDesignRepository(temp.toString() + '/', false);
		Customer acme = Objects.requireNonNull(repository.getCustomer("acme"));
		Path file = temp.resolve("customers/acme/modules/crm/crm.xml");
		Path gone = temp.resolve("gone.xml");
		Files.move(file, gone);
		try {
			MetaDataException e = assertThrows(MetaDataException.class, () -> repository.evictCachedMetaData(acme));

			assertTrue(String.valueOf(e.getMessage()).startsWith("The modules [customers/acme/modules/crm] are no longer in "), e.getMessage());
			assertLeads("after a refused eviction", Set.of(alices));
		}
		finally {
			Files.move(gone, file);
		}
	}

	@Test
	void theApplicationDoesNotStartWhenTheCustomersOwnModuleCannotBeRead() throws IOException {
		Path file = temp.resolve("customers/acme/modules/crm/crm.xml");
		Path gone = temp.resolve("gone.xml");
		Files.move(file, gone);
		Files.createSymbolicLink(file, file); // which no user can read
		String path = temp.toString() + '/';
		try {
			MetaDataException e = assertThrows(MetaDataException.class, () -> new LocalDesignRepository(path, false));

			assertTrue(String.valueOf(e.getMessage()).startsWith("Cannot read " + file), e.getMessage());
		}
		finally {
			Files.delete(file);
			Files.move(gone, file);
		}
	}

	/** Asserts the leads that a user of the customer reads with this scope on them. */
	private static void assertRows(String customerName, DocumentPermissionScope scope, Set<String> expected) {
		newSession(scoped(customerName, scope, "group"));

		assertLeads(customerName + ' ' + scope, expected);
	}

	/** Asserts the leads that the persistence's user reads, however they query them. */
	private static void assertLeads(String state, Set<String> expected) {
		Set<String> queried = new TreeSet<>();
		for (Bean bean : CORE.getPersistence().newDocumentQuery("crm", "Lead").<PersistentBean>beanResults()) {
			queried.add(bean.getBizId());
		}
		assertAll(state,
					() -> assertEquals(expected, leads(), "BizQL"),
					() -> assertEquals(expected, queried, "document query"));
	}

	private static Set<String> leads() {
		return new TreeSet<>(CORE.getPersistence().newBizQL("select bean.bizId from {crm.Lead} as bean").scalarResults(String.class));
	}

	@SuppressWarnings("resource") // the persistence owns the session
	private static List<?> hql(String hql) {
		return ((AbstractHibernatePersistence) AbstractPersistence.get()).getSession().createQuery(hql).list();
	}

	/** Makes a user with this scope of leads, and others of other documents. */
	private static UserImpl scoped(String customerName, DocumentPermissionScope scope, String dataGroupId) {
		UserImpl scopes = user(customerName);
		UserImpl result = new UserImpl() {
			private static final long serialVersionUID = 1L;

			@Override
			public DocumentPermissionScope getScope(String moduleName, String documentName) {
				return "Lead".equals(documentName) ? scope : scopes.getScope(moduleName, documentName);
			}
		};
		result.setCustomerName(customerName);
		result.setName(ALICE);
		result.setId(ALICE);
		result.setDataGroupId(dataGroupId);
		return result;
	}

	/** Makes a lead of the user's. */
	private static Lead lead(User user, String text) {
		Lead result = new Lead();
		result.setText(text);
		result.setBizCustomer(user.getCustomer().getName());
		result.setBizUserId(user.getId());
		return result;
	}

	/** Inserts a lead into a fixture customer's table and returns its bizId. */
	private static String row(String tableCustomerName, String customerName, String userId, String dataGroupId) {
		String result = UUID.randomUUID().toString();
		CORE.getPersistence().newSQL("insert into " + tableCustomerName.toUpperCase() + "_Lead (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizUserId, bizDataGroupId, text) " +
										"values (:id, 0, '20200101000000000x', 'k', :customer, :user, :group, 'taken')")
								.putParameter("id", result, false)
								.putParameter("customer", customerName, false)
								.putParameter("user", userId, false)
								.putParameter("group", dataGroupId, false)
								.execute();
		return result;
	}

	// ======== the tree ========

	/** Makes the tree: links to all that the application has, and copies of the fixture customers. */
	private static void makeTheTree(Path real) throws IOException, URISyntaxException {
		Path fixtures = Path.of(Objects.requireNonNull(CustomerModuleScopesH2Test.class.getResource("/customers/acme/acme.xml")).toURI()).getParent().getParent();
		try {
			for (File file : Objects.requireNonNull(real.toFile().listFiles())) {
				if (! "customers".equals(file.getName())) {
					Files.createSymbolicLink(temp.resolve(file.getName()), file.toPath());
				}
			}
			Path customers = Files.createDirectory(temp.resolve("customers"));
			for (File customer : Objects.requireNonNull(real.resolve("customers").toFile().listFiles())) {
				Files.createSymbolicLink(customers.resolve(customer.getName()), customer.toPath());
			}
			for (String fixture : FIXTURES) {
				copy(fixtures.resolve(fixture), customers.resolve(fixture));
			}
		}
		catch (@SuppressWarnings("unused") UnsupportedOperationException e) {
			abort("no symbolic links on this file system");
		}
	}

	private static void copy(Path from, Path to) throws IOException {
		try (Stream<Path> paths = Files.walk(from)) {
			for (Path path : paths.toList()) {
				Files.copy(path, to.resolve(from.relativize(path).toString()));
			}
		}
	}

	/** Reads metadata from a path from now on. */
	private static void read(String path) throws ReflectiveOperationException {
		Field absoluteBasePath = UtilImpl.class.getDeclaredField("absoluteBasePath");
		absoluteBasePath.setAccessible(true);
		absoluteBasePath.set(null, path);
		ProvidedRepositoryFactory.set(new DefaultRepository());
	}

	/** Makes the session factory again from the metadata read now. */
	private static void remakeTheSessionFactory() {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.rollback();
		persistence.disposeAllPersistenceInstances();
		AbstractPersistence.get().begin();
	}
}
