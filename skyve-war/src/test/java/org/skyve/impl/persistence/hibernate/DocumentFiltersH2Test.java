package org.skyve.impl.persistence.hibernate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.function.BiFunction;
import java.util.function.Consumer;

import org.hibernate.Filter;
import org.hibernate.Session;
import org.hibernate.engine.spi.SessionFactoryImplementor;
import org.hibernate.engine.spi.SharedSessionContractImplementor;
import org.hibernate.internal.FilterImpl;
import org.hibernate.persister.entity.AbstractEntityPersister;
import org.hibernate.persister.entity.EntityPersister;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.CORE;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.module.menu.ListItem;
import org.skyve.impl.metadata.module.menu.MenuGroupImpl;
import org.skyve.impl.metadata.repository.DefaultRepository;
import org.skyve.impl.metadata.repository.LocalDataStoreRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.document.DocumentMetaData;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Dynamic;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.model.Persistent;
import org.skyve.metadata.model.Persistent.ExtensionStrategy;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.test.domain.AllAttributesPersistent;
import modules.test.domain.TestDocument;
import modules.test.domain.UniqueConstraintPersistent;
import util.AbstractH2Test;

/**
 * Compares the filters that a session has enabled with those that the session factory defines: at any point, every entity
 * that a user's customer can reach must have exactly the filters of its document's scope, whatever an override of the
 * customer's makes of the document or of the one it extends.
 *
 * <p>A customer reaches a document's entity by the document's name, as {@code getDocumentEntityName()} resolves it: the
 * customer's own entity when there is one, and otherwise the vanilla entity. So these entities are not checked: those of
 * other customers, and the vanilla entity of a document for which the customer has its own. Any other is.
 *
 * <p>The overrides that the repository's customers do not have are put into the repository of the test. The mapping is the
 * one that was generated without them, as it is for any metadata that the generator takes another way.
 */
@SuppressWarnings({"static-method",
					"resource", // the persistence owns the session, and the application the session factory
					"java:S5976"}) // a test of each shape of override is named for the shape, and the shapes are not all made the same way
class DocumentFiltersH2Test extends AbstractH2Test {
	private static final String NONE = "NoneFilter";
	private static final String CUSTOMER_FILTER = "CustomerFilter";
	private static final String DATA_GROUP = "DataGroupIdFilter";
	private static final String USER_ID = "UserIdFilter";
	private static final String TEST = "test";

	/** An entity's document. */
	private record Doc(String moduleName, String documentName) {
		/** Returns the name of the vanilla entity. */
		String entityName() {
			return moduleName + documentName;
		}
	}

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

	// ======== the check ========

	/** Returns the checks of a customer's users: with no menu, with menus, and a super user. */
	private static List<Executable> checksOf(String customerName) {
		UserImpl menus = user(customerName);
		Customer customer = menus.getCustomer();
		for (Module module : customer.getModules()) {
			MenuGroupImpl menu = new MenuGroupImpl();
			menu.getItems().add(new ListItem());
			menus.putModuleMenu(module, menu);
		}
		assertFalse(menus.getAccessibleModuleNames().isEmpty());
		return List.of(() -> check(customerName + " no menu", user(customerName)),
						() -> check(customerName + " menus", menus),
						() -> check(customerName + " super user", new SuperUser(user(customerName))));
	}

	/** Checks a user once they are set, inside an elevation to each scope, nested in another, and after each. */
	private static void check(String name, User user) {
		newSession(user);
		check(name + " set", user, user::getScope);
		for (DocumentPermissionScope scope : DocumentPermissionScope.values()) {
			CORE.getPersistence().withDocumentPermissionScopes(scope, (Consumer<Persistence>) p -> {
				check(name + " in " + scope, user, (m, d) -> scope);
				p.withDocumentPermissionScopes(DocumentPermissionScope.global,
												(Consumer<Persistence>) q -> check(name + " in global in " + scope, user, (m, d) -> DocumentPermissionScope.global));
				check(name + " in " + scope + " after global", user, user::getScope);
			});
			check(name + " after " + scope, user, user::getScope);
		}
	}

	/** Checks every filter of the session's now against the scope that each document should have. */
	private static void check(String state, User user, BiFunction<String, String, DocumentPermissionScope> scopeOf) {
		Map<String, EntityPersister> persisters = sessionFactory().getMetamodel().entityPersisters();
		Map<String, Doc> reachable = reachable(user.getCustomer(), persisters.keySet());
		Set<String> defined = filteredEntities();

		Map<String, String> expected = new TreeMap<>();
		List<Executable> checks = new ArrayList<>();
		for (Entry<String, Doc> entity : reachable.entrySet()) {
			String entityName = entity.getKey();
			if (defined.contains(entityName)) {
				Doc doc = entity.getValue();
				expected.putAll(filters(entityName, user, scopeOf.apply(doc.moduleName(), doc.documentName())));
			}
			else {
				String root = ((AbstractEntityPersister) Objects.requireNonNull(persisters.get(entityName))).getRootEntityName();
				checks.add(() -> assertTrue(reachable.containsKey(root) && defined.contains(root), state + ": " + entityName + " is filtered by " + root));
			}
		}
		for (String entityName : defined) {
			checks.add(() -> assertTrue(reachable.containsKey(entityName) || isExcluded(entityName, user.getCustomer(), persisters.keySet()),
											state + ": " + entityName + " is checked or excluded"));
		}

		Map<String, String> enabled = new TreeMap<>();
		for (Entry<String, Filter> filter : ((SharedSessionContractImplementor) session()).getLoadQueryInfluencers().getEnabledFilters().entrySet()) {
			String entityName = entityName(filter.getKey());
			if (reachable.containsKey(entityName)) {
				enabled.put(filter.getKey(), String.valueOf(((FilterImpl) filter.getValue()).getParameters()));
			}
		}
		checks.add(() -> assertEquals(expected, enabled, state));
		assertAll(state, checks);
	}

	/** Returns the entities that a customer reaches by the names of the documents that it and the modules declare. */
	private static Map<String, Doc> reachable(Customer customer, Collection<String> entityNames) {
		Map<String, Doc> result = new TreeMap<>();
		for (Doc doc : docs(customer)) {
			String own = customer.getName() + doc.entityName();
			String entityName = entityNames.contains(own) ? own : doc.entityName();
			if (entityNames.contains(entityName)) {
				assertEquals(null, result.put(entityName, doc), entityName + " is of one document");
			}
		}
		return result;
	}

	/** Returns the documents of the customer's versions of the modules and of the modules themselves. */
	private static Set<Doc> docs(Customer customer) {
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		Set<Doc> result = new TreeSet<>((a, b) -> (a.moduleName() + '.' + a.documentName()).compareTo(b.moduleName() + '.' + b.documentName()));
		for (String moduleName : repository.getAllVanillaModuleNames()) {
			List<Module> versions = new ArrayList<>();
			versions.add(repository.getModule(null, moduleName));
			if (((CustomerImpl) customer).getModuleEntries().containsKey(moduleName)) {
				versions.add(repository.getModule(customer, moduleName));
			}
			for (Module version : versions) {
				for (Entry<String, DocumentRef> ref : Objects.requireNonNull(version).getDocumentRefs().entrySet()) {
					if (moduleName.equals(ref.getValue().getOwningModuleName())) {
						result.add(new Doc(moduleName, ref.getKey()));
					}
				}
			}
		}
		return result;
	}

	/** Determines whether an entity is another customer's, or a vanilla one that the customer has its own of. */
	private static boolean isExcluded(String entityName, Customer customer, Collection<String> entityNames) {
		if (entityNames.contains(customer.getName() + entityName)) {
			return true;
		}
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		for (String otherName : repository.getAllCustomerNames()) {
			if ((! otherName.equals(customer.getName())) && entityName.startsWith(otherName)) {
				Customer other = Objects.requireNonNull(repository.getCustomer(otherName));
				if (docs(other).stream().anyMatch(doc -> entityName.equals(otherName + doc.entityName()))) {
					return true;
				}
			}
		}
		return false;
	}

	/** Returns the names of the entities that the session factory defines filters of, each with all four. */
	private static Set<String> filteredEntities() {
		Set<String> result = new TreeSet<>();
		Set<String> names = filterNames();
		for (String name : names) {
			String entityName = entityName(name);
			assertTrue(names.containsAll(Set.of(entityName + NONE, entityName + CUSTOMER_FILTER, entityName + DATA_GROUP, entityName + USER_ID)), entityName);
			result.add(entityName);
		}
		assertFalse(result.isEmpty());
		return result;
	}

	/** Returns the name of a filter's entity. */
	private static String entityName(String filterName) {
		for (String suffix : List.of(NONE, CUSTOMER_FILTER, DATA_GROUP, USER_ID)) {
			if (filterName.endsWith(suffix)) {
				return filterName.substring(0, filterName.length() - suffix.length());
			}
		}
		throw new IllegalStateException(filterName);
	}

	/** Returns the filters, with their parameters, that a scope needs of an entity. */
	private static Map<String, String> filters(String entityName, User user, DocumentPermissionScope scope) {
		assertEquals(null, UtilImpl.CUSTOMER, "the harness is multi-tenant");
		Map<String, String> result = new TreeMap<>();
		if (scope == DocumentPermissionScope.none) {
			result.put(entityName + NONE, "{}");
		}
		else if (scope != DocumentPermissionScope.global) {
			result.put(entityName + CUSTOMER_FILTER, "{customerParam=" + user.getCustomer().getName() + '}');
			if ((scope != DocumentPermissionScope.customer) && (user.getDataGroupId() != null)) {
				result.put(entityName + DATA_GROUP, "{dataGroupIdParam=" + user.getDataGroupId() + '}');
			}
			if (scope == DocumentPermissionScope.user) {
				result.put(entityName + USER_ID, "{userIdParam=" + user.getId() + '}');
			}
		}
		return result;
	}

	/** Makes a user of a customer's with no menu, whose scopes differ from document to document. */
	private static UserImpl user(String customerName) {
		UserImpl result = new UserImpl() {
			private static final long serialVersionUID = 1L;

			@Override
			public DocumentPermissionScope getScope(String moduleName, String documentName) {
				DocumentPermissionScope[] scopes = DocumentPermissionScope.values();
				return scopes[Math.floorMod((moduleName + '.' + documentName).hashCode(), scopes.length)];
			}
		};
		result.setCustomerName(customerName);
		result.setName(customerName + " user");
		result.setId(customerName + " id");
		result.setDataGroupId(customerName + " group");
		return result;
	}

	/** Sets the user on the thread's persistence with no filter left on it, as a new one has. */
	private static void newSession(User user) {
		for (String name : filterNames()) {
			session().disableFilter(name);
		}
		AbstractPersistence.get().setUser(user);
	}

	/** Returns the names of the filters that the session factory defines. */
	private static Set<String> filterNames() {
		Set<String> result = new TreeSet<>();
		for (Object name : sessionFactory().getDefinedFilterNames()) {
			result.add((String) name);
		}
		return result;
	}

	private static Session session() {
		return ((AbstractHibernatePersistence) AbstractPersistence.get()).getSession();
	}

	private static SessionFactoryImplementor sessionFactory() {
		return (SessionFactoryImplementor) session().getSessionFactory();
	}

	/** Returns the test customer's version of the test module. */
	private static Module testModule() {
		return Objects.requireNonNull(ProvidedRepositoryFactory.getNullSafe().getCustomer(TEST)).getModule(TEST);
	}

	/** Puts an override of a document of the test module's into the repository for the test customer. */
	private void override(String documentName, Consumer<DocumentMetaData> change) {
		Customer customer = Objects.requireNonNull(repository.getCustomer(TEST));
		DocumentMetaData document = XMLMetaData.unmarshalDocumentFile(repository.path() + "modules/test/" + documentName + '/' + documentName + ".xml");
		change.accept(document);
		assertNotNull(repository.putDocument(customer, testModule(), document));
	}

	private static Persistent persistent(String name, ExtensionStrategy strategy) {
		Persistent result = new Persistent();
		result.setName(name);
		result.setStrategy(strategy);
		return result;
	}

	/** The application's repository, of this test only. */
	private static final class OverridingRepository extends LocalDataStoreRepository {
		private String path() {
			return absolutePath;
		}
	}
}
