package org.skyve.impl.persistence.hibernate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.function.BiFunction;
import java.util.function.Consumer;

import javax.xml.stream.XMLInputFactory;
import javax.xml.stream.XMLStreamConstants;
import javax.xml.stream.XMLStreamException;
import javax.xml.stream.XMLStreamReader;

import org.hibernate.Filter;
import org.hibernate.Session;
import org.hibernate.engine.spi.SessionFactoryImplementor;
import org.hibernate.engine.spi.SharedSessionContractImplementor;
import org.hibernate.internal.FilterImpl;
import org.hibernate.persister.entity.AbstractEntityPersister;
import org.junit.jupiter.api.function.Executable;
import org.skyve.CORE;
import org.skyve.impl.metadata.module.menu.ListItem;
import org.skyve.impl.metadata.module.menu.MenuGroupImpl;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;

/**
 * Checks every filter that a session has enabled, at any point, against what the files of the mapping and of the metadata
 * say, which are read here and not through Skyve's metadata or Hibernate: every entity at the top of a hierarchy has
 * exactly the filters of the scope of the document whose name reaches it, and any other, whoever's it is, has no rows.
 *
 * <p>A customer reaches a document's entity by the document's name: its own entity when its mapping file has one, and
 * otherwise the vanilla entity. The documents are those that the customer's version of a module declares and, whatever
 * the customer's version says, those that the module does.
 */
@SuppressWarnings("resource") // the persistence owns the session, and the application the session factory
final class DocumentFilterChecks {
	private static final String NONE = "NoneFilter";
	private static final String CUSTOMER = "CustomerFilter";
	private static final String DATA_GROUP = "DataGroupIdFilter";
	private static final String USER_ID = "UserIdFilter";
	/** What each filter is to do. */
	private static final Map<String, String> CONDITIONS = Map.of(NONE, "1=0",
																	CUSTOMER, "bizCustomer=:customerParam",
																	DATA_GROUP, "bizDataGroupId=:dataGroupIdParam",
																	USER_ID, "bizUserId=:userIdParam");
	private static final Map<String, String> PARAMETERS = Map.of(CUSTOMER, "customerParam", DATA_GROUP, "dataGroupIdParam", USER_ID, "userIdParam");

	/** An entity's document. */
	private record Doc(String moduleName, String documentName) {
		/** Returns the name of the vanilla entity. */
		String entityName() {
			return moduleName + documentName;
		}
	}

	/** What the files say, of the tree at {@link UtilImpl#getAbsoluteBasePath()} when it was last read. */
	private record Tree(String path,
						Map<String, String> rootsByEntityName, // of every entity
						Map<String, Set<String>> modulesByCustomer,
						Map<String, Set<Doc>> docsByNamespace) { // of modules/ and customers/<customer>/modules/
		// a value
	}

	private static Tree tree;

	private DocumentFilterChecks() {
		// static methods only
	}

	/** Returns the checks of a customer's users: with no menu, with menus, and a super user. */
	static List<Executable> checksOf(String customerName, String... undeclared) {
		UserImpl menus = user(customerName);
		for (Module module : menus.getCustomer().getModules()) {
			MenuGroupImpl menu = new MenuGroupImpl();
			menu.getItems().add(new ListItem());
			menus.putModuleMenu(module, menu);
		}
		assertFalse(menus.getAccessibleModuleNames().isEmpty());
		Set<String> missing = Set.of(undeclared);
		return List.of(() -> checkStates(customerName + " no menu", user(customerName), missing),
						() -> checkStates(customerName + " menus", menus, missing),
						() -> checkStates(customerName + " super user", new SuperUser(user(customerName)), missing));
	}

	/** Checks a user once they are set, inside an elevation to each scope, nested in another, and after each. */
	private static void checkStates(String name, User user, Set<String> undeclared) {
		newSession(user);
		check(name + " set", user, user::getScope, undeclared);
		for (DocumentPermissionScope scope : DocumentPermissionScope.values()) {
			CORE.getPersistence().withDocumentPermissionScopes(scope, (Consumer<Persistence>) p -> {
				check(name + " in " + scope, user, (m, d) -> scope, undeclared);
				p.withDocumentPermissionScopes(DocumentPermissionScope.global,
												(Consumer<Persistence>) q -> check(name + " in global in " + scope,
																					user,
																					(m, d) -> DocumentPermissionScope.global,
																					undeclared));
				check(name + " in " + scope + " after global", user, user::getScope, undeclared);
			});
			check(name + " after " + scope, user, user::getScope, undeclared);
		}
	}

	/** Checks every filter of the session's now against the scope that each document should have. */
	static void check(String state, User user, BiFunction<String, String, DocumentPermissionScope> scopeOf) {
		check(state, user, scopeOf, Set.of());
	}

	/**
	 * Checks every filter of the session's now against the scope that each document should have, where a test has had these
	 * documents (module.document), which the files declare, no longer declared.
	 */
	private static void check(String state,
								User user,
								BiFunction<String, String, DocumentPermissionScope> scopeOf,
								Set<String> undeclared) {
		Tree files = files();
		Map<String, String> expected = new TreeMap<>();
		for (String entityName : files.rootsByEntityName.values()) {
			expected.putAll(filters(entityName, user, DocumentPermissionScope.none));
		}
		for (Doc doc : docs(files, user.getCustomerName())) {
			String own = user.getCustomerName() + doc.entityName();
			String entityName = files.rootsByEntityName.containsKey(own) ? own : doc.entityName();
			if ((! undeclared.contains(doc.moduleName() + '.' + doc.documentName())) && entityName.equals(files.rootsByEntityName.get(entityName))) {
				expected.remove(entityName + NONE);
				expected.putAll(filters(entityName, user, scopeOf.apply(doc.moduleName(), doc.documentName())));
			}
		}

		Map<String, Filter> enabled = ((SharedSessionContractImplementor) session()).getLoadQueryInfluencers().getEnabledFilters();
		Map<String, String> actual = new TreeMap<>();
		for (Entry<String, Filter> filter : enabled.entrySet()) {
			actual.put(filter.getKey(), String.valueOf(((FilterImpl) filter.getValue()).getParameters()));
		}
		List<Executable> checks = new ArrayList<>();
		checks.add(() -> assertEquals(expected, actual));
		for (Entry<String, String> entity : files.rootsByEntityName.entrySet()) {
			checks.add(() -> assertConditions(entity.getKey(), entity.getValue(), expected.keySet(), enabled));
		}
		assertAll(state, checks);
	}

	/** Asserts that a query of an entity has the conditions of the filters expected of its root, and no others. */
	private static void assertConditions(String entityName, String root, Set<String> expected, Map<String, Filter> enabled) {
		AbstractEntityPersister persister = (AbstractEntityPersister) sessionFactory().getMetamodel().entityPersister(entityName);
		String fragment = persister.filterFragment("a", enabled).replaceAll("\\s", "");
		for (Entry<String, String> condition : CONDITIONS.entrySet()) {
			String filterName = root + condition.getKey();
			String parameter = PARAMETERS.get(condition.getKey());
			String sql = (parameter == null) ? condition.getValue() : condition.getValue().replace(parameter, filterName + '.' + parameter);
			assertEquals(Boolean.valueOf(expected.contains(filterName)), Boolean.valueOf(fragment.contains(sql)), entityName + ": " + sql + " in " + fragment);
		}
	}

	/** Returns the filters, with their parameters, that a scope needs of an entity. */
	private static Map<String, String> filters(String entityName, User user, DocumentPermissionScope scope) {
		Map<String, String> result = new TreeMap<>();
		if (scope == DocumentPermissionScope.none) {
			result.put(entityName + NONE, "{}");
		}
		else if (scope != DocumentPermissionScope.global) {
			if (UtilImpl.CUSTOMER == null) { // multi-tenant
				result.put(entityName + CUSTOMER, "{customerParam=" + user.getCustomerName() + '}');
			}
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
	static UserImpl user(String customerName) {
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
	static void newSession(User user) {
		clearFilters();
		AbstractPersistence.get().setUser(user);
	}

	/** Leaves the thread's persistence with no filter, as a new one has. */
	static void clearFilters() {
		for (Object name : sessionFactory().getDefinedFilterNames()) {
			session().disableFilter((String) name);
		}
	}

	private static Session session() {
		return ((AbstractHibernatePersistence) AbstractPersistence.get()).getSession();
	}

	private static SessionFactoryImplementor sessionFactory() {
		return (SessionFactoryImplementor) session().getSessionFactory();
	}

	// ======== the files ========

	/** Returns the documents of the modules, and of a customer's versions of the modules it has. */
	private static Set<Doc> docs(Tree files, String customerName) {
		Set<Doc> result = new TreeSet<>((a, b) -> (a.moduleName() + '.' + a.documentName()).compareTo(b.moduleName() + '.' + b.documentName()));
		result.addAll(files.docsByNamespace.get("modules/"));
		for (Doc doc : files.docsByNamespace.getOrDefault(customersModules(customerName), Set.of())) {
			if (files.modulesByCustomer.get(customerName).contains(doc.moduleName())) {
				result.add(doc);
			}
		}
		return result;
	}

	private static String customersModules(String customerName) {
		return "customers/" + customerName + "/modules/";
	}

	/** Returns what the files say, and checks that the session factory was made from them. */
	private static Tree files() {
		String path = Objects.requireNonNull(UtilImpl.getAbsoluteBasePath());
		if ((tree == null) || (! path.equals(tree.path))) {
			Tree result = new Tree(path, new TreeMap<>(), new TreeMap<>(), new TreeMap<>());
			readModules(result, "modules/");
			for (File module : directories(path + "modules")) {
				readMapping(result, new File(module, "domain/" + module.getName() + "_orm.hbm.xml"));
			}
			for (File customer : directories(path + "customers")) {
				String customerName = customer.getName();
				Set<String> modules = result.modulesByCustomer.computeIfAbsent(customerName, key -> new TreeSet<>());
				read(new File(customer, customerName + ".xml"), reader -> {
					if (reader.isStartElement() && "module".equals(reader.getLocalName()) && (reader.getAttributeCount() > 0)) {
						modules.add(reader.getAttributeValue(null, "name"));
					}
				});
				readModules(result, customersModules(customerName));
				readMapping(result, new File(customer, "modules/orm.hbm.xml"));
			}
			tree = result;
		}

		Set<String> filterNames = new TreeSet<>();
		for (String root : tree.rootsByEntityName.values()) {
			CONDITIONS.keySet().forEach(suffix -> filterNames.add(root + suffix));
		}
		Set<String> defined = new TreeSet<>();
		sessionFactory().getDefinedFilterNames().forEach(name -> defined.add((String) name));
		assertEquals(filterNames, defined, "the session factory is of these files");
		return tree;
	}

	/** Reads the documents that the modules in a namespace declare as their own. */
	private static void readModules(Tree files, String namespace) {
		Set<Doc> docs = files.docsByNamespace.computeIfAbsent(namespace, key -> new HashSet<>());
		for (File module : directories(files.path + namespace)) {
			read(new File(module, module.getName() + ".xml"), reader -> {
				if (reader.isStartElement() && "document".equals(reader.getLocalName())) {
					String ref = reader.getAttributeValue(null, "ref");
					if ((ref != null) && (reader.getAttributeValue(null, "moduleRef") == null)) {
						docs.add(new Doc(module.getName(), ref));
					}
				}
			});
		}
	}

	/** Reads the entities of a mapping file, and checks that the top of each hierarchy has the four filters. */
	private static void readMapping(Tree files, File file) {
		Deque<String> entityNames = new ArrayDeque<>(); // of the elements open, from the innermost
		Map<String, String> conditions = new TreeMap<>();
		Set<String> entityElements = Set.of("class", "subclass", "joined-subclass");
		read(file, reader -> {
			String element = (reader.isStartElement() || reader.isEndElement()) ? reader.getLocalName() : "";
			if (reader.isStartElement() && entityElements.contains(element)) {
				entityNames.push(reader.getAttributeValue(null, "entity-name"));
				files.rootsByEntityName.put(entityNames.peek(), entityNames.peekLast());
			}
			else if (reader.isStartElement() && "filter".equals(element)) {
				conditions.put(reader.getAttributeValue(null, "name"), reader.getAttributeValue(null, "condition"));
			}
			else if (reader.isEndElement() && entityElements.contains(element)) {
				String entityName = entityNames.pop();
				if (entityNames.isEmpty()) {
					Map<String, String> expected = new TreeMap<>();
					CONDITIONS.forEach((suffix, condition) -> expected.put(entityName + suffix, condition));
					assertEquals(expected, conditions, entityName);
					conditions.clear();
				}
				else {
					assertTrue(conditions.isEmpty(), entityName + " has no filters");
				}
			}
		});
	}

	/** Returns the directories in a directory, none when there is no such directory. */
	private static List<File> directories(String path) {
		File[] result = new File(path).listFiles(File::isDirectory);
		return (result == null) ? List.of() : List.of(result);
	}

	/** Something done at each event in an XML file. */
	@FunctionalInterface
	private interface Event {
		void on(XMLStreamReader reader) throws XMLStreamException;
	}

	/** Reads an XML file, if it is there. */
	private static void read(File file, Event event) {
		if (! file.exists()) {
			return;
		}
		XMLInputFactory factory = XMLInputFactory.newInstance();
		factory.setProperty(XMLInputFactory.SUPPORT_DTD, Boolean.FALSE);
		try (InputStream in = Files.newInputStream(file.toPath())) {
			XMLStreamReader reader = factory.createXMLStreamReader(in);
			while (reader.next() != XMLStreamConstants.END_DOCUMENT) {
				event.on(reader);
			}
		}
		catch (IOException e) {
			throw new UncheckedIOException(e);
		}
		catch (XMLStreamException e) {
			throw new IllegalStateException(file.toString(), e);
		}
	}
}
