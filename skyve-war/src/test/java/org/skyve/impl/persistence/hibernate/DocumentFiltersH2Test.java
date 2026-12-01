package org.skyve.impl.persistence.hibernate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.persistence.hibernate.DocumentFilterChecks.check;
import static org.skyve.impl.persistence.hibernate.DocumentFilterChecks.checksOf;
import static org.skyve.impl.persistence.hibernate.DocumentFilterChecks.newSession;
import static org.skyve.impl.persistence.hibernate.DocumentFilterChecks.user;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.UUID;
import java.util.function.Consumer;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.UniqueConstraintViolationException;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.AssociationImpl;
import org.skyve.impl.metadata.repository.DefaultRepository;
import org.skyve.impl.metadata.repository.LocalDataStoreRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.document.DocumentMetaData;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Dynamic;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.model.Persistent;
import org.skyve.metadata.model.Persistent.ExtensionStrategy;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.test.domain.AllAttributesPersistent;
import modules.test.domain.MappedExtensionUniqueJoinedStrategy;
import modules.test.domain.MappedSubclassedUniqueJoinedStrategy;
import modules.test.domain.OverrideLinkTarget;
import modules.test.domain.TestDocument;
import modules.test.domain.UniqueConstraintPersistent;
import util.AbstractH2Test;

/**
 * Compares the filters that a session has enabled with those that it should have, by {@link DocumentFilterChecks}, for every
 * customer and kind of user, after saves and deletes, and whatever an override of the customer's makes of a document or of
 * the one it extends.
 *
 * <p>The overrides that the repository's customers do not have are put into the repository of the test. The mapping is the
 * one that was generated without them, as it is for any metadata that the generator takes another way.
 */
@SuppressWarnings({"static-method", "java:S5976"}) // a test of each shape of override is named for the shape, and the shapes are not all made the same way
class DocumentFiltersH2Test extends AbstractH2Test {
	private static final String TEST = "test";
	private static final String UNIQUE_BASE = "MappedExtensionUniqueJoinedStrategy";
	private static final String UNIQUE_SUB = "MappedSubclassedUniqueJoinedStrategy";
	private static final String UNIQUE_TABLE = "TEST_MappedExtensionUniqueJoinedStrategy";

	private ProvidedRepository original;
	private OverridingRepository repository;
	private User superUser;

	@BeforeEach
	void makeTheRepository() {
		original = ProvidedRepositoryFactory.getNullSafe();
		superUser = CORE.getPersistence().getUser();
		repository = new OverridingRepository();
		DefaultRepository chain = new DefaultRepository();
		chain.removeDelegate(1);
		chain.addDelegate(repository);
		ProvidedRepositoryFactory.set(chain);
	}

	@AfterEach
	void restore() {
		ProvidedRepositoryFactory.set(original);
		AbstractPersistence.get().setUser(superUser);
	}

	// ======== the customers of the repository ========

	@Test
	void everyCustomersUsersHaveTheFiltersOfTheirScopes() {
		List<Executable> checks = new ArrayList<>();
		for (String customerName : repository.getAllCustomerNames()) {
			checks.addAll(checksOf(customerName));
		}
		assertAll(checks);
	}

	/** A user leaves nothing of theirs on the entities of the next, of any customer. */
	@Test
	void aUserSetAfterAnotherHasTheFiltersOfTheirOwnScopes() {
		for (String first : repository.getAllCustomerNames()) {
			for (String second : repository.getAllCustomerNames()) {
				newSession(user(first));
				User user = user(second);
				AbstractPersistence.get().setUser(user);
				check(second + " after " + first, user, user::getScope);
			}
		}
	}

	/** A single customer's installation applies no customer filters. */
	@Test
	void theUsersOfASingleCustomerHaveTheFiltersOfTheirScopes() {
		UtilImpl.CUSTOMER = TEST;
		try {
			assertAll(checksOf(TEST));
		}
		finally {
			UtilImpl.CUSTOMER = null;
		}
	}

	// ======== saving and deleting ========

	@Test
	void aSaveAndItsUniqueCheckLeaveTheFiltersOfTheUsersScopes() {
		User user = user(CUSTOMER);
		newSession(user);
		UniqueConstraintPersistent bean = new DataBuilder().fixture(FixtureType.crud).build(TestDocument.UNIQUE_CONSTRAINT_PERSISTENT);

		CORE.getPersistence().save(bean);

		check("after a save", user, user::getScope);
	}

	@Test
	void aDeleteAndItsReferentialChecksLeaveTheFiltersOfTheUsersScopes() {
		User user = user(CUSTOMER);
		newSession(user);
		AllAttributesPersistent bean = new DataBuilder().fixture(FixtureType.crud).build(TestDocument.ALL_ATTRIBUTES_PERSISTENT);
		bean = CORE.getPersistence().save(bean);
		check("after a save", user, user::getScope);

		CORE.getPersistence().delete(bean);

		check("after a delete", user, user::getScope);
	}

	@Test
	void aSaveOfASubclassWiderThanTheDocumentItExtendsLeavesTheFiltersOfTheUsersScopes() {
		assertAll(() -> saveASubclass(CUSTOMER, DocumentPermissionScope.none, DocumentPermissionScope.global),
					() -> saveASubclass(TEST, DocumentPermissionScope.user, DocumentPermissionScope.customer));
	}

	@Test
	void aSaveOfASubclassNarrowerThanTheDocumentItExtendsLeavesTheFiltersOfTheUsersScopes() {
		assertAll(() -> saveASubclass(CUSTOMER, DocumentPermissionScope.customer, DocumentPermissionScope.none),
					() -> saveASubclass(TEST, DocumentPermissionScope.global, DocumentPermissionScope.user));
	}

	/** The check is of the constraints of the sub-class and of the document it extends. */
	@Test
	void aSaveThatViolatesAUniqueConstraintLeavesTheFiltersOfTheUsersScopes() {
		User user = subclassUser(CUSTOMER, UNIQUE_BASE, DocumentPermissionScope.none, UNIQUE_SUB, DocumentPermissionScope.global);
		uniqueRow("taken");
		newSession(user);
		MappedSubclassedUniqueJoinedStrategy bean = unique("taken");
		Persistence p = CORE.getPersistence();

		assertThrows(UniqueConstraintViolationException.class, () -> p.save(bean));

		check("after a violation", user, user::getScope);
	}

	/** The reference is put into the metadata, and not mapped, so the check's query fails too. */
	@Test
	void aDeleteOfABeanThatASubclassRefersToLeavesTheFiltersOfTheUsersScopes() {
		UserImpl user = subclassUser(CUSTOMER, "OverrideJoinedBase", DocumentPermissionScope.none, "OverrideJoinedSub", DocumentPermissionScope.global);
		Customer customer = user.getCustomer();
		override(customer, "OverrideJoinedSub", document -> {
			AssociationImpl association = new AssociationImpl();
			association.setName("linked");
			association.setDisplayName("Linked");
			association.setType(AssociationType.aggregation);
			association.setDocumentName("OverrideLinkTarget");
			document.getAttributes().add(association);
		});
		((CustomerImpl) customer).determineDependencies();
		newSession(user);
		OverrideLinkTarget bean = CORE.getPersistence().save(OverrideLinkTarget.newInstance());
		check("after a save", user, user::getScope);
		Persistence p = CORE.getPersistence();

		assertThrows(DomainException.class, () -> p.delete(bean));

		check("after a failed delete", user, user::getScope);
	}

	@Test
	void aSaveThatLosesItsOptimisticLockLeavesTheFiltersOfTheUsersScopes() {
		User user = subclassUser(CUSTOMER, UNIQUE_BASE, DocumentPermissionScope.none, UNIQUE_SUB, DocumentPermissionScope.global);
		newSession(user);
		Persistence p = CORE.getPersistence();
		MappedSubclassedUniqueJoinedStrategy bean = p.save(unique("locked"));
		p.newSQL("update " + UNIQUE_TABLE + " set bizVersion = 7 where bizId = :id").putParameter("id", bean.getBizId(), false).execute();
		bean.setText("stale");

		assertThrows(DomainException.class, () -> p.save(bean));

		check("after a lost lock", user, user::getScope);
	}

	/** A save resets the document it saves to the user's own scope, inside an elevation as well. */
	@Test
	void aSaveInAnElevationLeavesTheOthersElevatedAndTheUsersScopesAfterIt() {
		User user = subclassUser(CUSTOMER, UNIQUE_BASE, DocumentPermissionScope.none, UNIQUE_SUB, DocumentPermissionScope.global);
		newSession(user);

		CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, (Consumer<Persistence>) p -> {
			p.save(unique("elevated"));
			check("in an elevation after a save",
					user,
					(m, d) -> UNIQUE_BASE.equals(d) ? user.getScope(m, d) : DocumentPermissionScope.customer);
		});

		check("after the elevation", user, user::getScope);
	}

	@Test
	void aBizletThatThrowsLeavesTheFiltersOfTheUsersScopes() {
		checkBizlet(x -> {
			throw new DomainException("refused");
		});
	}

	@Test
	void aBizletThatElevatesLeavesTheFiltersOfTheUsersScopes() {
		checkBizlet(x -> CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.global,
																				(Consumer<Persistence>) p -> p.newDocumentQuery(TEST, UNIQUE_BASE).beanResults()));
	}

	@Test
	void aBizletThatElevatesAndThrowsLeavesTheFiltersOfTheUsersScopes() {
		checkBizlet(x -> CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.global, (Consumer<Persistence>) p -> {
			throw new DomainException("refused");
		}));
	}

	@Test
	void aBizletThatSavesAndDeletesLeavesTheFiltersOfTheUsersScopes() {
		checkBizlet(x -> {
			Persistence p = CORE.getPersistence();
			OverrideLinkTarget other = p.save(OverrideLinkTarget.newInstance());
			p.delete(other);
		});
	}

	@Test
	void aBizletThatSavesABeanOfTheDocumentItExtendsLeavesTheFiltersOfTheUsersScopes() {
		checkBizlet(x -> {
			MappedExtensionUniqueJoinedStrategy other = new DataBuilder().fixture(FixtureType.crud).build(TestDocument.MAPPED_EXTENSION_UNIQUE_JOINED_STRATEGY);
			other.setText("other " + System.nanoTime());
			CORE.getPersistence().save(other);
		});
	}

	/** Runs something as a bean of an ORM sub-class is about to be saved, has been saved, and is loaded in the unique check. */
	private void checkBizlet(Consumer<Object> work) {
		User user = subclassUser(CUSTOMER, UNIQUE_BASE, DocumentPermissionScope.none, UNIQUE_SUB, DocumentPermissionScope.global);
		uniqueRow("in the way");
		for (String event : List.of("preSave", "postSave", "postLoad")) {
			CORE.getPersistence().evictAllCached(); // so that the row in the way is loaded
			newSession(user);
			boolean[] called = new boolean[1];
			repository.bizlet = new EventBizlet(event, x -> {
				called[0] = true;
				work.accept(x);
			});
			try {
				CORE.getPersistence().save(unique("postLoad".equals(event) ? "in the way" : event));
			}
			catch (@SuppressWarnings("unused") DomainException e) {
				// the Bizlet threw, or the row was in the way
			}
			finally {
				repository.bizlet = null;
			}

			assertTrue(called[0], event);
			check("after " + event, user, user::getScope);
		}
	}

	/** Inserts a row of the harness customer's of the sub-class that has unique constraints, with this text. */
	private static void uniqueRow(String text) {
		String id = UUID.randomUUID().toString();
		CORE.getPersistence().newSQL("insert into " + UNIQUE_TABLE + " (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizUserId, text) " +
										"values (:id, 0, '20200101000000000x', 'k', :customer, 'bob', :text)")
								.putParameter("id", id, false)
								.putParameter("customer", CUSTOMER, false)
								.putParameter("text", text, false)
								.execute();
		CORE.getPersistence().newSQL("insert into TEST_MappedSubclassedUniqueJoinedStrategy (bizId) values (:id)")
								.putParameter("id", id, false)
								.execute();
	}

	/** Makes a bean of the sub-class that has unique constraints. */
	private static MappedSubclassedUniqueJoinedStrategy unique(String text) {
		MappedSubclassedUniqueJoinedStrategy result = new DataBuilder().fixture(FixtureType.crud).build(TestDocument.MAPPED_SUBCLASSED_UNIQUE_JOINED_STRATEGY);
		result.setText(text);
		return result;
	}

	/** Saves a bean of an ORM sub-class, as a user with these scopes, and checks them after. */
	private static void saveASubclass(String customerName, DocumentPermissionScope base, DocumentPermissionScope sub) throws Exception {
		User user = subclassUser(customerName, "OverrideJoinedBase", base, "OverrideJoinedSub", sub);
		newSession(user);
		PersistentBean bean = user.getCustomer().getModule(TEST).getDocument(user.getCustomer(), "OverrideJoinedSub").newInstance(user);

		CORE.getPersistence().save(bean);

		check(customerName + " after a save", user, user::getScope);
	}

	/** Makes a user with these scopes of a document of the test module and of one that extends it. */
	private static UserImpl subclassUser(String customerName,
											String baseName,
											DocumentPermissionScope base,
											String subName,
											DocumentPermissionScope sub) {
		UserImpl scopes = user(customerName);
		UserImpl result = new UserImpl() {
			private static final long serialVersionUID = 1L;

			@Override
			public DocumentPermissionScope getScope(String moduleName, String documentName) {
				if (baseName.equals(documentName)) {
					return base;
				}
				return subName.equals(documentName) ? sub : scopes.getScope(moduleName, documentName);
			}
		};
		result.setCustomerName(customerName);
		result.setName(scopes.getName());
		result.setId(scopes.getId());
		result.setDataGroupId(scopes.getDataGroupId());
		return result;
	}

	// ======== the overrides that they do not have ========

	/** Dynamic too, as a persistent document that is not dynamic must be mapped, and the mapping was generated without it. */
	@Test
	void aMappedBaseMadePersistent() {
		override("OverrideMappedBase", document -> {
			document.setPersistent(persistent("TEST_OverrideMappedBase", null));
			document.setDynamic(new Dynamic());
		});
		assertAll(checksOf(TEST));
	}

	@Test
	void aPersistentBaseMadeMapped() {
		override("OverrideJoinedBase", document -> document.setPersistent(persistent("TEST_OverrideJoinedBase", ExtensionStrategy.mapped)));
		assertAll(checksOf(TEST));
	}

	@Test
	void aPersistentBaseMadeTransient() {
		override("OverrideJoinedBase", document -> document.setPersistent(null));
		assertAll(checksOf(TEST));
	}

	@Test
	void aSubclassMadeTransient() {
		override("OverrideJoinedSub", document -> document.setPersistent(null));
		assertAll(checksOf(TEST));
	}

	@Test
	void aSubclassThatExtendsNothing() {
		override("OverrideJoinedSub", document -> document.setExtends(null));
		assertAll(checksOf(TEST));
	}

	@Test
	void aDocumentMadeTransient() {
		override("OverrideLinkTarget", document -> document.setPersistent(null));
		assertAll(checksOf(TEST));
	}

	@Test
	void aDocumentMadeDynamic() {
		override("OverrideLinkTarget", document -> document.setDynamic(new Dynamic()));
		assertAll(checksOf(TEST));
	}

	@Test
	void aDocumentThatExtendsACustomersOwn() {
		override("OverrideLinkTarget", document -> {
			Extends inherits = new Extends();
			inherits.setDocumentName("OverrideCustomerOnly");
			document.setExtends(inherits);
		});
		assertAll(checksOf(TEST));
	}

	@Test
	void aDocumentLeftOut() {
		testModule().getDocumentRefs().remove("OverrideLinkTarget");
		assertAll(checksOf(TEST));
	}

	@Test
	void aDocumentTakenFromAnotherModule() {
		DocumentRef ref = new DocumentRef();
		ref.setOwningModuleName("admin");
		ref.setReferencedModuleName("admin");
		testModule().getDocumentRefs().put("OverrideLinkTarget", ref);
		assertAll(checksOf(TEST));
	}

	/** Nothing declares its entity's document any more, as when the customer's version of the module has gone. */
	@Test
	void aCustomersOwnDocumentLeftOut() {
		testModule().getDocumentRefs().remove("OverrideCustomerOnly");
		assertAll(checksOf(TEST, "test.OverrideCustomerOnly"));
	}

	@Test
	void aModuleThatTheCustomerNoLongerOverrides() {
		testModule(); // loaded with the customer
		repository.vanillaTestModule = true;
		assertEquals(repository.getModule(null, TEST), testModule());
		assertAll(checksOf(TEST, "test.OverrideCustomerOnly"));
	}

	@Test
	void aModuleThatTheCustomerNoLongerHas() {
		((CustomerImpl) Objects.requireNonNull(repository.getCustomer(TEST))).getModuleEntries().remove(TEST);
		assertAll(checksOf(TEST, "test.OverrideCustomerOnly"));
	}

	/** The rest of the walk, and the entities that no document names, are left with no rows. */
	@Test
	void aWalkThatThrowsLeavesNoRowsOfWhatItDidNotReach() {
		User user = user(TEST);
		newSession(user);
		repository.failingModule = TEST;

		AbstractPersistence persistence = AbstractPersistence.get();
		assertThrows(IllegalStateException.class, () -> persistence.setUser(user));
		repository.failingModule = null;

		check("after a walk that threw",
				user,
				(m, d) -> isBeforeTestModule(m) ? user.getScope(m, d) : DocumentPermissionScope.none);
	}

	/** Determines whether the walk reaches a module before the test module. */
	private static boolean isBeforeTestModule(String moduleName) {
		List<String> names = ProvidedRepositoryFactory.getNullSafe().getAllVanillaModuleNames();
		return names.indexOf(moduleName) < names.indexOf(TEST);
	}

	/** Returns the test customer's version of the test module. */
	private static Module testModule() {
		return Objects.requireNonNull(ProvidedRepositoryFactory.getNullSafe().getCustomer(TEST)).getModule(TEST);
	}

	/** Puts an override of a document of the test module's into the repository for the test customer. */
	private void override(String documentName, Consumer<DocumentMetaData> change) {
		override(Objects.requireNonNull(repository.getCustomer(TEST)), documentName, change);
	}

	/** Puts an override of a document of the test module's into the repository for a customer. */
	private void override(Customer customer, String documentName, Consumer<DocumentMetaData> change) {
		DocumentMetaData document = XMLMetaData.unmarshalDocumentFile(repository.path() + "modules/test/" + documentName + '/' + documentName + ".xml");
		change.accept(document);
		assertNotNull(repository.putDocument(customer, customer.getModule(TEST), document));
	}

	private static Persistent persistent(String name, ExtensionStrategy strategy) {
		Persistent result = new Persistent();
		result.setName(name);
		result.setStrategy(strategy);
		return result;
	}

	/** A Bizlet of the sub-class that has unique constraints, which does something at one event. */
	private static final class EventBizlet extends Bizlet<Bean> {
		private final String event;
		private final Consumer<Object> work;

		private EventBizlet(String event, Consumer<Object> work) {
			this.event = event;
			this.work = work;
		}

		@Override
		public void preSave(Bean bean) {
			on("preSave", bean);
		}

		@Override
		public void postSave(Bean bean) {
			on("postSave", bean);
		}

		@Override
		public void postLoad(Bean bean) {
			on("postLoad", bean);
		}

		private void on(String name, Bean bean) {
			if (event.equals(name)) {
				work.accept(bean);
			}
		}
	}

	/** The application's repository, of this test only. */
	private static final class OverridingRepository extends LocalDataStoreRepository {
		private EventBizlet bizlet;
		private boolean vanillaTestModule;
		private String failingModule;

		@Override
		public Module getModule(Customer customer, String moduleName) {
			if (moduleName.equals(failingModule)) {
				throw new IllegalStateException("the walk failed");
			}
			return super.getModule((vanillaTestModule && TEST.equals(moduleName)) ? null : customer, moduleName);
		}

		private String path() {
			return absolutePath;
		}

		@Override
		@SuppressWarnings("unchecked")
		public <T extends Bean> Bizlet<T> getBizlet(Customer customer, Document document, boolean runtime) {
			return ((bizlet != null) && UNIQUE_SUB.equals(document.getName())) ?
						(Bizlet<T>) bizlet :
						super.getBizlet(customer, document, runtime);
		}
	}
}
