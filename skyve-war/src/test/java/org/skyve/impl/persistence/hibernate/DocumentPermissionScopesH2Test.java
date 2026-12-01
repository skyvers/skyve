package org.skyve.impl.persistence.hibernate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assumptions.abort;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;
import java.util.UUID;
import java.util.function.Consumer;
import java.util.function.Function;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.DefaultRepository;
import org.skyve.impl.metadata.repository.LocalDataStoreRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.domain.AdminDocument;
import modules.admin.domain.DataGroup;
import modules.admin.domain.Tag;
import util.AbstractH2TestTruncate;

/**
 * Tests the rows that ordinary users read when their document permission scopes are set, elevated and reset, as real
 * {@code admin.BasicUser} users, never super users, whose own scopes would hide a scope that leaked. {@code BasicUser}
 * reads {@code admin.Tag} in user scope and has no privilege on {@code admin.DataGroup}. The rows are read with document
 * queries, which only the Hibernate filters restrict. Commits, as a persistence of a user's own reads the rows, so each
 * test ends by truncating.
 */
class DocumentPermissionScopesH2Test extends AbstractH2TestTruncate {
	private static final String OTHER_CUSTOMER = "test2";
	private static final Set<String> NOTHING = Set.of();

	@TempDir
	Path empty;

	private ProvidedRepository original;
	private RemovableRepository repository;
	private User superUser;
	private UserImpl alice;
	private UserImpl bob;
	private String alices;
	private String bobs;
	private String otherCustomers;

	/**
	 * Commits a tag of each user's, one of another customer's and a data group, and reads the rows as each user once, so
	 * that the metadata needed is loaded.
	 */
	@BeforeEach
	void makeUsersAndRows() {
		original = ProvidedRepositoryFactory.getNullSafe();
		repository = new RemovableRepository();
		DefaultRepository chain = new DefaultRepository();
		chain.removeDelegate(1);
		chain.addDelegate(repository);
		ProvidedRepositoryFactory.set(chain);

		superUser = CORE.getPersistence().getUser();
		alice = basicUser("alice");
		bob = basicUser("bob");
		alices = tag(alice, CUSTOMER);
		bobs = tag(bob, CUSTOMER);
		otherCustomers = tag(basicUser("carol"), OTHER_CUSTOMER);
		DataGroup group = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.DATA_GROUP);
		CORE.getPersistence().save(group);
		CORE.getPersistence().commit(false);

		for (User user : List.of(alice, bob)) {
			newPersistence(user);
			tags();
			dataGroups();
			CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, (Consumer<Persistence>) p -> dataGroups());
		}
	}

	/**
	 * Puts back the repository and the super user, whose persistence truncates the rows, and removes the other customer's
	 * tag, which the harness's truncate (scoped to its own customer) leaves.
	 */
	@AfterEach
	void restore() {
		repository.findModules();
		ProvidedRepositoryFactory.set(original);
		newPersistence(superUser);
		CORE.getPersistence().newSQL("delete from WHO_Office").execute();
		CORE.getPersistence().newSQL("delete from ADM_Tag where bizCustomer = :customer")
								.putParameter("customer", OTHER_CUSTOMER, false)
								.execute();
		CORE.getPersistence().commit(false);
	}

	// ======== setting the user ========

	@Test
	void aUserReadsOnlyTheirOwnRows() {
		newPersistence(alice);

		assertEquals(Set.of(alices), tags());
		assertEquals(0, dataGroups());
	}

	@Test
	void aUserSetOnANewPersistenceReadsOnlyTheirOwnRowsWhenTheModulesCannotBeListed() {
		repository.loseModules();

		newPersistence(alice);

		assertAll(() -> assertEquals(Set.of(alices), tags(), "their own tags only"),
					() -> assertEquals(0, dataGroups(), "no privilege on data groups"));
	}

	@Test
	void aUserSetOnAnotherUsersPersistenceReadsOnlyTheirOwnRows() {
		newPersistence(alice);

		setUser(bob);

		assertEquals(Set.of(bobs), tags());
	}

	@Test
	void aUserSetOnAnotherUsersPersistenceReadsOnlyTheirOwnRowsWhenTheModulesCannotBeListed() {
		newPersistence(alice);
		repository.loseModules();

		setUser(bob);

		assertEquals(Set.of(bobs), tags());
	}

	@Test
	void aUserWhoLosesARoleReadsNothingOfItsOnceTheyAreSetAgain() {
		newPersistence(alice);
		alice.clearAllPermissionsAndMenus();

		setUser(alice);

		assertEquals(NOTHING, tags());
	}

	// ======== elevating ========

	@Test
	void anElevationReadsTheCustomersRowsAndTheUserTheirOwnAfterwards() {
		newPersistence(alice);

		Function<Persistence, Set<String>> read = p -> tags();
		Set<String> elevated = CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, read);

		assertEquals(Set.of(alices, bobs), elevated);
		assertEquals(Set.of(alices), tags());
		assertEquals(0, dataGroups());
	}

	@Test
	void anElevationThatReturnsNothingLeavesTheUserTheirOwnRows() {
		newPersistence(alice);
		Set<String> elevated = new TreeSet<>();

		CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.global, (Consumer<Persistence>) p -> elevated.addAll(tags()));

		assertEquals(Set.of(alices, bobs, otherCustomers), elevated);
		assertEquals(Set.of(alices), tags());
	}

	@Test
	void anElevationLeavesTheUserTheirOwnRowsWhenTheModulesCannotBeListedAfterIt() {
		newPersistence(alice);

		CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.global, (Consumer<Persistence>) p -> repository.loseModules());

		assertAll(() -> assertEquals(Set.of(alices), tags(), "their own tags only"),
					() -> assertEquals(0, dataGroups(), "no privilege on data groups"));
	}

	@Test
	void anElevationThatThrowsLeavesTheUserTheirOwnRows() {
		newPersistence(alice);
		Persistence p = CORE.getPersistence();
		Consumer<Persistence> failing = x -> {
			throw new IllegalStateException("work failed");
		};

		assertThrows(IllegalStateException.class, () -> p.withDocumentPermissionScopes(DocumentPermissionScope.global, failing));

		assertEquals(Set.of(alices), tags());
		assertEquals(0, dataGroups());
	}

	/** The reset of an inner elevation is to the user's own scopes, not to the outer elevation's. */
	@Test
	void anElevationInsideAnotherLeavesTheRestOfItTheUsersOwnRows() {
		newPersistence(alice);

		Function<Persistence, Set<String>> elevateAndRead = p -> {
			p.withDocumentPermissionScopes(DocumentPermissionScope.customer, (Consumer<Persistence>) inner -> tags());
			return tags();
		};
		Set<String> afterInner = CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.global, elevateAndRead);

		assertEquals(Set.of(alices), afterInner);
		assertEquals(Set.of(alices), tags());
	}

	@Test
	void aUserSetInsideAnElevationReadsOnlyTheirOwnRowsAfterIt() {
		newPersistence(alice);

		CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.global, (Consumer<Persistence>) p -> setUser(bob));

		assertEquals(Set.of(bobs), tags());
	}

	// ======== evicting metadata ========

	@Test
	void anEvictionOfACustomersMetadataLeavesAUserTheirOwnRows() {
		newPersistence(superUser);
		repository.evictCachedMetaData(superUser.getCustomer());

		newPersistence(alice);

		assertAll(() -> assertEquals(Set.of(alices), tags(), "their own tags only"),
					() -> assertEquals(0, dataGroups(), "no privilege on data groups"));
	}

	/**
	 * In a multi-tenant installation an eviction is of one customer's metadata, so a module that only other customers have
	 * keeps its metadata and its mapping.
	 */
	@Test
	void anEvictionWithAModuleMissingIsRefusedAndAUserOfAnotherCustomerReadsNoRowsOfIt() throws IOException {
		insertOffice();
		UserImpl demo = new UserImpl();
		demo.setCustomerName("demo");
		demo.setName("demo");
		demo.setId("demo");
		newPersistence(demo);
		assertEquals(0, offices());
		newPersistence(superUser);
		assertFalse(((CustomerImpl) superUser.getCustomer()).getModuleEntries().containsKey("whosin"));
		repository.loseModule("whosin");

		MetaDataException refused = null;
		try {
			repository.evictCachedMetaData(superUser.getCustomer());
		}
		catch (MetaDataException e) {
			refused = e;
		}
		newPersistence(demo);

		MetaDataException thrown = refused;
		assertAll(() -> assertEquals(0, offices(), "rows of another customer's"),
					() -> assertNotNull(thrown, "the eviction was refused"));
	}

	@Test
	void anEvictionOfAllMetadataWithTheModulesMissingIsRefusedAndLeavesThePersistence() {
		newPersistence(alice);
		repository.loseModules();

		assertThrows(MetaDataException.class, () -> repository.evictCachedMetaData(null));

		assertEquals(Set.of(alices), tags(), "on the same persistence");
		newPersistence(bob);
		assertEquals(Set.of(bobs), tags(), "and on a new one");
	}

	/**
	 * Inserts and commits a row of the module that the harness customer does not have.
	 */
	private static void insertOffice() {
		newPersistence(AbstractPersistence.get().getUser());
		CORE.getPersistence().newSQL("insert into WHO_Office (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizUserId) " +
										"values (:id, 0, '20200101000000000x', 'k', :customer, 'bob')")
								.putParameter("id", UUID.randomUUID().toString(), false)
								.putParameter("customer", CUSTOMER, false)
								.execute();
		CORE.getPersistence().commit(false);
	}

	/**
	 * Counts the offices that the thread persistence's user reads.
	 */
	private static int offices() {
		return CORE.getPersistence().newDocumentQuery("whosin", "Office").<PersistentBean>beanResults().size();
	}

	/**
	 * Commits and closes the thread's persistence and starts one for the user, as a request does.
	 */
	private static void newPersistence(User user) {
		AbstractPersistence.get().commit(true);
		AbstractPersistence result = AbstractPersistence.get();
		result.setUser(user);
		result.begin();
	}

	/**
	 * Sets the user on the thread's persistence.
	 */
	private static void setUser(User user) {
		AbstractPersistence.get().setUser(user);
	}

	/**
	 * Makes a {@code BasicUser} of the harness customer, in memory only, with their menus.
	 */
	private UserImpl basicUser(String name) {
		UserImpl result = new UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName(name);
		result.setId(UUID.randomUUID().toString());
		result.addRole((RoleImpl) Objects.requireNonNull(superUser.getCustomer().getModule(AppConstants.ADMIN_MODULE_NAME).getRole("BasicUser")));
		ProvidedRepositoryFactory.getNullSafe().resetMenus(result);
		assertFalse(result.getAccessibleModuleNames().isEmpty());
		return result;
	}

	/**
	 * Saves a tag of a user's, as a row of a customer's, and returns its bizId.
	 */
	private static String tag(User owner, String customerName) {
		Tag result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.TAG);
		result.setName("Tag " + UUID.randomUUID());
		result.setBizUserId(owner.getId());
		result.setBizCustomer(customerName);
		return CORE.getPersistence().save(result).getBizId();
	}

	/**
	 * Returns the bizIds of the tags that the thread persistence's user reads.
	 */
	private static Set<String> tags() {
		DocumentQuery query = CORE.getPersistence().newDocumentQuery(AdminDocument.TAG);
		Set<String> result = new TreeSet<>();
		for (Bean tag : query.<PersistentBean>beanResults()) {
			result.add(tag.getBizId());
		}
		return result;
	}

	/**
	 * Counts the data groups that the thread persistence's user reads.
	 */
	private static int dataGroups() {
		return CORE.getPersistence().newDocumentQuery(AdminDocument.DATA_GROUP).<PersistentBean>beanResults().size();
	}

	/**
	 * The repository of an application, whose modules directory can be taken away while it runs.
	 */
	private final class RemovableRepository extends LocalDataStoreRepository {
		private final String path = absolutePath;

		/** Reads from a directory with no modules directory, as though it had been removed or could not be listed. */
		void loseModules() {
			absolutePath = empty.toString() + '/';
		}

		/** Reads from a directory with links to the application's own metadata, but for one module's. */
		void loseModule(String moduleName) throws IOException {
			try {
				Path modules = Files.createDirectory(empty.resolve("modules"));
				for (File module : Objects.requireNonNull(new File(path + "modules").listFiles())) {
					if (! moduleName.equals(module.getName())) {
						Files.createSymbolicLink(modules.resolve(module.getName()), module.toPath());
					}
				}
				Files.createSymbolicLink(empty.resolve("customers"), new File(path + "customers").toPath());
			}
			catch (@SuppressWarnings("unused") UnsupportedOperationException e) {
				abort("no symbolic links on this file system");
			}
			loseModules();
		}

		/** Reads from the application's own directory again. */
		void findModules() {
			absolutePath = path;
		}
	}
}
