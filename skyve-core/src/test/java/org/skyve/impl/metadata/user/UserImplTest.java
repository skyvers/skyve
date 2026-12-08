package org.skyve.impl.metadata.user;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.lenient;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Consumer;

import org.junit.jupiter.api.Test;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.module.menu.ListItem;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.router.Router;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.module.ModuleMemberTestSupport;
import org.skyve.metadata.module.menu.Menu;
import org.skyve.metadata.module.menu.MenuItem;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.UserAccess;
import org.skyve.metadata.view.View.ViewType;

class UserImplTest {

	@Test
	@SuppressWarnings("static-method")
	void getCustomerThrowsWhenUserHasNoCustomerName() {
		UserImpl user = new UserImpl();
		user.setName("fred");

		MetaDataException e = assertThrows(MetaDataException.class, user::getCustomer);
		assertEquals("User fred has no customer", e.getMessage());
	}

	@Test
	@SuppressWarnings("static-method")
	void getCustomerThrowsWhenCustomerDoesNotExist() {
		ProvidedRepository previousRepository = ProvidedRepositoryFactory.get();
		ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
		try {
			UserImpl user = new UserImpl();
			user.setName("fred");
			user.setCustomerName("nowhere");

			MetaDataException e = assertThrows(MetaDataException.class, user::getCustomer);
			assertEquals("Customer nowhere for user fred does not exist", e.getMessage());
		}
		finally {
			ProvidedRepositoryFactory.set(previousRepository);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void getCustomerReturnsTheRepositoryCustomer() {
		Customer customer = mock(Customer.class);
		ProvidedRepository repository = mock(ProvidedRepository.class);
		when(repository.getCustomer("acme")).thenReturn(customer);
		ProvidedRepository previousRepository = ProvidedRepositoryFactory.get();
		ProvidedRepositoryFactory.set(repository);
		try {
			UserImpl user = new UserImpl();
			user.setCustomerName("acme");

			assertSame(customer, user.getCustomer());
		}
		finally {
			ProvidedRepositoryFactory.set(previousRepository);
		}
	}
	@Test
	@SuppressWarnings("static-method")
	void testSetLanguageTag() {
		UserImpl user = new UserImpl();
		assertNull(user.getLocale());
		assertNull(user.getLanguageTag());
		user.setLanguageTag(Locale.FRENCH.getLanguage());
		assertEquals(Locale.FRENCH.getLanguage(), user.getLanguageTag());
		assertEquals(Locale.FRENCH, user.getLocale());
	}
	
	@Test
	@SuppressWarnings("static-method")
	void testSetWebLocaleWithoutLanguageTag() {
		UserImpl user = new UserImpl();
		assertNull(user.getLocale());
		assertNull(user.getLanguageTag());
		user.setWebLocale(Locale.CHINESE);
		assertNull(user.getLanguageTag());
		assertEquals(Locale.CHINESE, user.getLocale());
	}
	
	@Test
	@SuppressWarnings("static-method")
	void testSetWebLocaleWithLanguageTag() {
		UserImpl user = new UserImpl();
		assertNull(user.getLocale());
		assertNull(user.getLanguageTag());
		user.setLanguageTag(Locale.FRENCH.getLanguage());
		assertEquals(Locale.FRENCH.getLanguage(), user.getLanguageTag());
		user.setWebLocale(Locale.CHINESE);
		assertEquals(Locale.FRENCH.getLanguage(), user.getLanguageTag());
		assertEquals(Locale.FRENCH, user.getLocale());
	}
	
	@Test
	@SuppressWarnings("static-method")
	void testLocaleSerialization() {
		UserImpl user = new UserImpl();
		assertNull(user.getLocale());
		assertNull(user.getLanguageTag());
		user = UtilImpl.cloneBySerialization(user);
		assertNull(user.getLocale());
		assertNull(user.getLanguageTag());
		user.setWebLocale(Locale.CHINESE);
		user = UtilImpl.cloneBySerialization(user);
		assertNull(user.getLocale());
		assertNull(user.getLanguageTag());
		user.setLanguageTag(Locale.FRENCH.getLanguage());
		user = UtilImpl.cloneBySerialization(user);
		assertEquals(Locale.FRENCH.getLanguage(), user.getLanguageTag());
		assertEquals(Locale.FRENCH, user.getLocale());
	}

	@Test
	@SuppressWarnings("static-method")
	void testSetAndGetId() {
		UserImpl user = new UserImpl();
		user.setId("test-id-123");
		assertEquals("test-id-123", user.getId());
	}

	@Test
	@SuppressWarnings("static-method")
	void testSetAndGetName() {
		UserImpl user = new UserImpl();
		assertNull(user.getName());
		user.setName("testuser");
		assertEquals("testuser", user.getName());
	}

	@Test
	@SuppressWarnings("static-method")
	void testSetAndGetPasswordHash() {
		UserImpl user = new UserImpl();
		assertNull(user.getPasswordHash());
		user.setPasswordHash("hashedpw");
		assertEquals("hashedpw", user.getPasswordHash());
	}

	@Test
	@SuppressWarnings("static-method")
	void testSetAndGetPasswordChangeRequired() {
		UserImpl user = new UserImpl();
		assertFalse(user.isPasswordChangeRequired());
		user.setPasswordChangeRequired(true);
		assertTrue(user.isPasswordChangeRequired());
	}

	@Test
	@SuppressWarnings("static-method")
	void testSetAndGetContactId() {
		UserImpl user = new UserImpl();
		assertNull(user.getContactId());
		user.setContactId("contact-123");
		assertEquals("contact-123", user.getContactId());
	}

	@Test
	@SuppressWarnings("static-method")
	void testSetAndGetContactName() {
		UserImpl user = new UserImpl();
		assertNull(user.getContactName());
		user.setContactName("John Doe");
		assertEquals("John Doe", user.getContactName());
	}

	@Test
	@SuppressWarnings("static-method")
	void testSetAndGetContactImageId() {
		UserImpl user = new UserImpl();
		assertNull(user.getContactImageId());
		user.setContactImageId("image-abc");
		assertEquals("image-abc", user.getContactImageId());
	}

	@Test
	@SuppressWarnings("static-method")
	void testSetAndGetCustomerName() {
		UserImpl user = new UserImpl();
		assertNull(user.getCustomerName());
		user.setCustomerName("acme");
		assertEquals("acme", user.getCustomerName());
	}

	@Test
	@SuppressWarnings("static-method")
	void testSetAndGetDataGroupId() {
		UserImpl user = new UserImpl();
		assertNull(user.getDataGroupId());
		user.setDataGroupId("group-1");
		assertEquals("group-1", user.getDataGroupId());
	}

	@Test
	@SuppressWarnings("static-method")
	void testSetAndGetHomeModuleName() {
		UserImpl user = new UserImpl();
		assertNull(user.getHomeModuleName());
		user.setHomeModuleName("admin");
		assertEquals("admin", user.getHomeModuleName());
	}

	@Test
	@SuppressWarnings("static-method")
	void testSetAndGetLegacyId() {
		UserImpl user = new UserImpl();
		assertNull(user.getLegacyId());
		user.setLegacyId("BHM-42");
		assertEquals("BHM-42", user.getLegacyId());
		user.setLegacyId(null);
		assertNull(user.getLegacyId());
	}

	@Test
	@SuppressWarnings("static-method")
	void testLegacyIdSurvivesSerialization() {
		UserImpl user = new UserImpl();
		user.setLegacyId("BHM-42");
		user = UtilImpl.cloneBySerialization(user);
		assertEquals("BHM-42", user.getLegacyId());
	}

	@Test
	@SuppressWarnings("static-method")
	void testGetAttributesReturnsEmptyMapByDefault() {
		UserImpl user = new UserImpl();
		Map<String, Object> attributes = user.getAttributes();
		assertNotNull(attributes);
		assertTrue(attributes.isEmpty());
	}

	@Test
	@SuppressWarnings("static-method")
	void testSetSessionIdAndGetSessionId() {
		UserImpl user = new UserImpl();
		user.setSessionId("session-xyz");
		assertEquals("session-xyz", user.getSessionId());
	}

	@Test
	@SuppressWarnings("static-method")
	void testGetContactAvatarInitialsWithFirstAndLastName() {
		UserImpl user = new UserImpl();
		user.setContactName("John Doe");
		String initials = user.getContactAvatarInitials();
		assertNotNull(initials);
		assertEquals("JD", initials);
	}

	@Test
	@SuppressWarnings("static-method")
	void testGetContactAvatarInitialsWithSingleName() {
		UserImpl user = new UserImpl();
		user.setContactName("John");
		String initials = user.getContactAvatarInitials();
		assertNotNull(initials);
		assertEquals("J", initials);
	}

	@Test
	@SuppressWarnings("static-method")
	void testGetContactAvatarInitialsWithNullName() {
		UserImpl user = new UserImpl();
		String initials = user.getContactAvatarInitials();
		assertNotNull(initials);
		assertEquals("??", initials);
	}

	@Test
	@SuppressWarnings("static-method")
	void testGetContactImageUrlNullWhenNoImageId() {
		UserImpl user = new UserImpl();
		assertNull(user.getContactImageUrl(64, 64));
	}

	@Test
	@SuppressWarnings("static-method")
	void testGetContactImageUrlContainsImageId() {
		UserImpl user = new UserImpl();
		user.setContactImageId("img-123");
		String url = user.getContactImageUrl(100, 200);
		assertNotNull(url);
		assertTrue(url.contains("img-123"));
		assertTrue(url.contains("100"));
		assertTrue(url.contains("200"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testGetFullyQualifiedDocumentNamesEmptyByDefault() {
		UserImpl user = new UserImpl();
		Set<String> names = user.getFullyQualifiedDocumentNames();
		assertNotNull(names);
		assertTrue(names.isEmpty());
	}

	@Test
	@SuppressWarnings("static-method")
	void testGetModuleMenuNullWhenNotSet() {
		UserImpl user = new UserImpl();
		assertNull(user.getModuleMenu("admin"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testPutAndGetModuleMenu() {
		UserImpl user = new UserImpl();
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");
		Menu menu = mock(Menu.class);
		when(menu.getItems()).thenReturn(new ArrayList<>());
		user.putModuleMenu(module, menu);
		assertEquals(menu, user.getModuleMenu("admin"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testClearModuleMenus() {
		UserImpl user = new UserImpl();
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");
		Menu menu = mock(Menu.class);
		user.putModuleMenu(module, menu);
		user.clearModuleMenus();
		assertNull(user.getModuleMenu("admin"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testGetAccessibleModuleNamesEmptyWhenNoMenus() {
		UserImpl user = new UserImpl();
		Set<String> accessible = user.getAccessibleModuleNames();
		assertNotNull(accessible);
		assertTrue(accessible.isEmpty());
	}

	@Test
	@SuppressWarnings("static-method")
	void testGetAccessibleModuleNamesIncludesModulesWithMenuItems() {
		UserImpl user = new UserImpl();
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");
		Menu menu = mock(Menu.class);
		MenuItem item = mock(MenuItem.class);
		java.util.List<MenuItem> items = new ArrayList<>();
		items.add(item);
		when(menu.getItems()).thenReturn(items);
		user.putModuleMenu(module, menu);
		Set<String> accessible = user.getAccessibleModuleNames();
		assertTrue(accessible.contains("admin"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testIsInRoleReturnsFalseWhenNoRoles() {
		UserImpl user = new UserImpl();
		assertFalse(user.isInRole("admin", "SomeRole"));
	}

	// --- addRole / putDocumentPermission ---

	private static RoleImpl buildRole(Module module, String roleName, String documentName, DocumentPermission permission) {
		DocumentPrivilege priv = new DocumentPrivilege();
		priv.setName(documentName);
		priv.setPermission(permission);

		RoleImpl role = new RoleImpl();
		role.setOwningModule(module);
		role.setName(roleName);
		role.getPrivileges().add(priv);
		return role;
	}

	@Test
	@SuppressWarnings("static-method")
	void testAddRoleAddsRoleName() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");

		RoleImpl role = buildRole(module, "BasicUser", "User", DocumentPermission._R__G);

		UserImpl user = new UserImpl();
		user.addRole(role);
		assertTrue(user.isInRole("admin", "BasicUser"));
	}

	/**
	 * Answers {@link UserImpl#canUseCockpit()} for a user of a customer with the given cockpit roles
	 * who holds the given admin module roles.
	 */
	private static boolean canUseCockpit(Set<String> cockpitRoles, String... userRoleNames) {
		return canUseCockpit(new UserImpl(), cockpitRoles, userRoleNames);
	}

	/**
	 * Answers {@link UserImpl#canUseCockpit()}, or its override, for the given user, made a user of a customer with the given
	 * cockpit roles who holds the given admin module roles.
	 */
	static boolean canUseCockpit(UserImpl user, Set<String> cockpitRoles, String... userRoleNames) {
		CustomerImpl customer = new CustomerImpl();
		customer.getCockpitRoles().addAll(cockpitRoles);
		// admin.BasicUser is also a text search role, so the cockpit is shown to follow only its own roles
		customer.getTextSearchRoles().add("admin.BasicUser");
		ProvidedRepository repository = mock(ProvidedRepository.class);
		// lenient: SuperUserTest runs this under MockitoExtension's strict stubs, and SuperUser never reads its customer
		lenient().when(repository.getCustomer("acme")).thenReturn(customer);
		ProvidedRepository previousRepository = ProvidedRepositoryFactory.get();
		ProvidedRepositoryFactory.set(repository);
		try {
			Module module = mock(Module.class);
			when(module.getName()).thenReturn("admin");
			user.setCustomerName("acme");
			for (String userRoleName : userRoleNames) {
				user.addRole(buildRole(module, userRoleName, "User", DocumentPermission._R__G));
			}
			return user.canUseCockpit();
		}
		finally {
			ProvidedRepositoryFactory.set(previousRepository);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void canUseCockpitIsFalseForACustomerWithNoCockpitRoles() {
		assertFalse(canUseCockpit(Set.of(), "BasicUser"));
	}

	@Test
	@SuppressWarnings("static-method")
	void canUseCockpitIsTrueForAUserWithACockpitRole() {
		assertTrue(canUseCockpit(Set.of("admin.Pilot", "admin.BasicUser"), "Clerk", "BasicUser"));
	}

	@Test
	@SuppressWarnings("static-method")
	void canUseCockpitIsFalseForAUserWithoutACockpitRole() {
		assertFalse(canUseCockpit(Set.of("admin.Pilot"), "BasicUser"));
	}

	/**
	 * Answers {@link UserImpl#canUseAgents()}, or its override, for the given user, made a user of a customer with the given
	 * agent roles who holds the given admin module roles.
	 */
	static boolean canUseAgents(UserImpl user, Set<String> agentRoles, String... userRoleNames) {
		CustomerImpl customer = new CustomerImpl();
		customer.getAgentRoles().addAll(agentRoles);
		// admin.BasicUser is also a cockpit role, so agents are shown to follow only their own roles
		customer.getCockpitRoles().add("admin.BasicUser");
		ProvidedRepository repository = mock(ProvidedRepository.class);
		// lenient: SuperUserTest runs this under MockitoExtension's strict stubs, and SuperUser never reads its customer
		lenient().when(repository.getCustomer("acme")).thenReturn(customer);
		ProvidedRepository previousRepository = ProvidedRepositoryFactory.get();
		ProvidedRepositoryFactory.set(repository);
		try {
			Module module = mock(Module.class);
			when(module.getName()).thenReturn("admin");
			user.setCustomerName("acme");
			for (String userRoleName : userRoleNames) {
				user.addRole(buildRole(module, userRoleName, "User", DocumentPermission._R__G));
			}
			return user.canUseAgents();
		}
		finally {
			ProvidedRepositoryFactory.set(previousRepository);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void canUseAgentsIsFalseForACustomerWithNoAgentRoles() {
		assertFalse(canUseAgents(new UserImpl(), Set.of(), "BasicUser"));
	}

	@Test
	@SuppressWarnings("static-method")
	void canUseAgentsIsTrueForAUserWithAnAgentRole() {
		assertTrue(canUseAgents(new UserImpl(), Set.of("admin.Clerk", "admin.AgentUser"), "BasicUser", "AgentUser"));
	}

	@Test
	@SuppressWarnings("static-method")
	void canUseAgentsIsFalseForAUserWithoutAnAgentRole() {
		assertFalse(canUseAgents(new UserImpl(), Set.of("admin.AgentUser"), "BasicUser"));
	}

	@Test
	@SuppressWarnings("static-method")
	void actedByIsNullUntilSetAndThenReturnsWhatWasSet() {
		UserImpl user = new UserImpl();
		String before = user.getActedBy();
		user.setActedBy("agent token Claude Desktop (3f9c1a2b)");
		String after = user.getActedBy();
		assertNull(before);
		assertEquals("agent token Claude Desktop (3f9c1a2b)", after);
	}

	@Test
	@SuppressWarnings("static-method")
	void testAddRoleIdempotent() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");

		RoleImpl role = buildRole(module, "BasicUser", "User", DocumentPermission._R__G);

		UserImpl user = new UserImpl();
		user.addRole(role);
		user.addRole(role); // second add should be a no-op
		// scope should still be global (not doubled)
		assertEquals(DocumentPermissionScope.global, user.getScope("admin", "User"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testGetScopeNoneWhenNoPermission() {
		UserImpl user = new UserImpl();
		assertEquals(DocumentPermissionScope.none, user.getScope("admin", "User"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testGetScopeReflectsAddedRole() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("myModule");

		RoleImpl role = buildRole(module, "Editor", "MyDoc", DocumentPermission.CRUDC);
		UserImpl user = new UserImpl();
		user.addRole(role);
		assertEquals(DocumentPermissionScope.customer, user.getScope("myModule", "MyDoc"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanAccessDocumentAfterAddRole() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");

		RoleImpl role = buildRole(module, "Viewer", "Report", DocumentPermission._R__G);
		UserImpl user = new UserImpl();
		user.addRole(role);

		Document doc = mock(Document.class);
		when(doc.getOwningModuleName()).thenReturn("admin");
		when(doc.getName()).thenReturn("Report");

		assertTrue(user.canAccessDocument(doc));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanAccessDocumentReturnsFalseWhenNoPermission() {
		UserImpl user = new UserImpl();

		Document doc = mock(Document.class);
		when(doc.getOwningModuleName()).thenReturn("admin");
		when(doc.getName()).thenReturn("Report");

		assertFalse(user.canAccessDocument(doc));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanCreateDocumentWithCRUDG() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");

		RoleImpl role = buildRole(module, "Admin", "Config", DocumentPermission.CRUDG);
		UserImpl user = new UserImpl();
		user.addRole(role);

		Document doc = mock(Document.class);
		when(doc.getOwningModuleName()).thenReturn("admin");
		when(doc.getName()).thenReturn("Config");

		assertTrue(user.canCreateDocument(doc));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanCreateDocumentReturnsFalseForReadOnly() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");

		RoleImpl role = buildRole(module, "ReadOnly", "Config", DocumentPermission._R__G);
		UserImpl user = new UserImpl();
		user.addRole(role);

		Document doc = mock(Document.class);
		when(doc.getOwningModuleName()).thenReturn("admin");
		when(doc.getName()).thenReturn("Config");

		assertFalse(user.canCreateDocument(doc));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanReadDocument() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("mod");

		RoleImpl role = buildRole(module, "Role1", "Doc1", DocumentPermission._R__U);
		UserImpl user = new UserImpl();
		user.addRole(role);

		Document doc = mock(Document.class);
		when(doc.getOwningModuleName()).thenReturn("mod");
		when(doc.getName()).thenReturn("Doc1");

		assertTrue(user.canReadDocument(doc));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanUpdateDocument() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("mod");

		RoleImpl role = buildRole(module, "Updater", "Doc1", DocumentPermission.CRU_G);
		UserImpl user = new UserImpl();
		user.addRole(role);

		Document doc = mock(Document.class);
		when(doc.getOwningModuleName()).thenReturn("mod");
		when(doc.getName()).thenReturn("Doc1");

		assertTrue(user.canUpdateDocument(doc));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanDeleteDocument() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("mod");

		RoleImpl role = buildRole(module, "Deleter", "Doc2", DocumentPermission.CRUDD);
		UserImpl user = new UserImpl();
		user.addRole(role);

		Document doc = mock(Document.class);
		when(doc.getOwningModuleName()).thenReturn("mod");
		when(doc.getName()).thenReturn("Doc2");

		assertTrue(user.canDeleteDocument(doc));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanExecuteActionAfterActionPrivilege() {
		ActionPrivilege actionPriv = new ActionPrivilege();
		actionPriv.setDocumentName("Task");
		actionPriv.setName("Execute");

		Module module = mock(Module.class);
		when(module.getName()).thenReturn("tasks");

		RoleImpl role = new RoleImpl();
		role.setOwningModule(module);
		role.setName("Executor");
		role.getPrivileges().add(actionPriv);

		UserImpl user = new UserImpl();
		user.addRole(role);

		Document doc = mock(Document.class);
		when(doc.getOwningModuleName()).thenReturn("tasks");
		when(doc.getName()).thenReturn("Task");

		assertTrue(user.canExecuteAction(doc, "Execute"));
		assertFalse(user.canExecuteAction(doc, "Other"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testClearAllPermissionsAndMenus() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");

		RoleImpl role = buildRole(module, "Admin", "User", DocumentPermission.CRUDG);
		UserImpl user = new UserImpl();
		user.addRole(role);

		// sanity check
		assertTrue(user.isInRole("admin", "Admin"));

		user.clearAllPermissionsAndMenus();
		assertFalse(user.isInRole("admin", "Admin"));
		assertEquals(DocumentPermissionScope.none, user.getScope("admin", "User"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanReadBeanGlobalScope() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");

		RoleImpl role = buildRole(module, "Admin", "User", DocumentPermission._R__G);
		UserImpl user = new UserImpl();
		user.setCustomerName("myCustomer");
		user.addRole(role);

		assertTrue(user.canReadBean("someId", "admin", "User", "anyCustomer", null, null));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanReadBeanCustomerScope() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");

		RoleImpl role = buildRole(module, "Admin", "User", DocumentPermission._R__C);
		UserImpl user = new UserImpl();
		user.setCustomerName("myCustomer");
		user.addRole(role);

		assertTrue(user.canReadBean("someId", "admin", "User", "myCustomer", null, null));
		assertFalse(user.canReadBean("someId", "admin", "User", "otherCustomer", null, null));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanReadBeanDataGroupScope() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");

		RoleImpl role = buildRole(module, "Admin", "User", DocumentPermission._R__D);
		UserImpl user = new UserImpl();
		user.setCustomerName("myCustomer");
		user.setDataGroupId("group1");
		user.addRole(role);

		// Same customer and data group — allowed
		assertTrue(user.canReadBean("someId", "admin", "User", "myCustomer", "group1", null));
		// Different customer — denied
		assertFalse(user.canReadBean("someId", "admin", "User", "otherCustomer", "group1", null));
		// Same customer, different data group — denied
		assertFalse(user.canReadBean("someId", "admin", "User", "myCustomer", "group2", null));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanReadBeanDataGroupScopeWithNullDataGroup() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");

		RoleImpl role = buildRole(module, "Admin", "User", DocumentPermission._R__D);
		UserImpl user = new UserImpl();
		user.setCustomerName("myCustomer");
		// dataGroupId is null on user — means user sees all groups in their customer
		user.addRole(role);

		assertTrue(user.canReadBean("someId", "admin", "User", "myCustomer", "anyGroup", null));
		assertFalse(user.canReadBean("someId", "admin", "User", "otherCustomer", "anyGroup", null));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanReadBeanUserScope() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");

		RoleImpl role = buildRole(module, "Admin", "User", DocumentPermission._R__U);
		UserImpl user = new UserImpl();
		user.setCustomerName("myCustomer");
		user.setDataGroupId("group1");
		user.setId("userId1");
		user.addRole(role);

		// Same customer, group and user — allowed
		assertTrue(user.canReadBean("someId", "admin", "User", "myCustomer", "group1", "userId1"));
		// Different user — denied
		assertFalse(user.canReadBean("someId", "admin", "User", "myCustomer", "group1", "userId2"));
		// Different customer — denied
		assertFalse(user.canReadBean("someId", "admin", "User", "otherCustomer", "group1", "userId1"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanReadBeanNoReadPermission() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");

		// _____: no permissions at all (no read)
		RoleImpl role = buildRole(module, "Admin", "User", DocumentPermission._____);
		UserImpl user = new UserImpl();
		user.setCustomerName("myCustomer");
		user.addRole(role);

		assertFalse(user.canReadBean("someId", "admin", "User", "myCustomer", null, null));
	}

	@Test
	@SuppressWarnings("static-method")
	void testToStringContainsNameAndCustomer() {
		UserImpl user = new UserImpl();
		user.setName("jdoe");
		user.setCustomerName("acme");
		user.setId("abc123");
		String s = user.toString();
		assertTrue(s.contains("jdoe"));
		assertTrue(s.contains("acme"));
		assertTrue(s.contains("abc123"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanAccessDocumentReturnsTrueWhenPermissionSet() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("myModule");

		RoleImpl role = buildRole(module, "MyRole", "MyDoc", DocumentPermission._R__G);
		UserImpl user = new UserImpl();
		user.addRole(role);

		Document doc = mock(Document.class);
		when(doc.getOwningModuleName()).thenReturn("myModule");
		when(doc.getName()).thenReturn("MyDoc");

		assertTrue(user.canAccessDocument(doc));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanAccessDocumentReturnsFalseWhenNoPermissionSet() {
		UserImpl user = new UserImpl();

		Document doc = mock(Document.class);
		when(doc.getOwningModuleName()).thenReturn("myModule");
		when(doc.getName()).thenReturn("MyDoc");

		assertFalse(user.canAccessDocument(doc));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanAccessContentReturnsFalseWhenRestricted() {
		TestUserImpl user = new TestUserImpl();
		user.setCustomerName("myCustomer");
		user.setId("userId1");

		org.skyve.impl.metadata.repository.module.ContentRestriction restriction =
				new org.skyve.impl.metadata.repository.module.ContentRestriction();
		restriction.setDocumentName("Contact");
		restriction.setAttributeName("photo");
		user.callAddContentRestriction("myModule", restriction);

		assertFalse(user.canAccessContent("bizId", "myModule", "Contact", "myCustomer", null, "userId1", "photo"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCanAccessContentReturnsTrueWhenExplicitlyPermitted() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("myModule");

		// Give the user permission to read the document
		RoleImpl role = buildRole(module, "MyRole", "Contact", DocumentPermission._R__G);
		TestUserImpl user = new TestUserImpl();
		user.setCustomerName("myCustomer");
		user.setId("userId1");
		user.addRole(role);

		org.skyve.impl.metadata.repository.module.ContentPermission permission =
				new org.skyve.impl.metadata.repository.module.ContentPermission();
		permission.setDocumentName("Contact");
		permission.setAttributeName("photo");
		user.callAddContentPermission("myModule", permission);

		assertTrue(user.canAccessContent("bizId", "myModule", "Contact", "myCustomer", null, "userId1", "photo"));
	}

	/** Helper subclass to expose protected methods for testing. */
	private static class TestUserImpl extends UserImpl {
		private static final long serialVersionUID = 1L;
		void callAddContentRestriction(String moduleName, org.skyve.impl.metadata.repository.module.ContentRestriction restriction) {
			addContentRestriction(moduleName, restriction);
		}
		void callAddContentPermission(String moduleName, org.skyve.impl.metadata.repository.module.ContentPermission permission) {
			addContentPermission(moduleName, permission);
		}
		void callPutDocumentPermission(String moduleName, String documentName, DocumentPermission permission) {
			putDocumentPermission(moduleName, documentName, permission);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testCreateClientUserPopulatesAllFields() {
		TestUserImpl user = new TestUserImpl();
		user.setId("user-1");
		user.setName("jdoe");
		user.setContactId("contact-1");
		user.setContactName("John Doe");
		user.setCustomerName("myCustomer");
		user.setDataGroupId("dg-1");
		user.callPutDocumentPermission("myModule", "MyDoc", DocumentPermission.CRUDG);

		org.skyve.impl.metadata.user.ClientUserData clientUser = user.createClientUser();

		assertNotNull(clientUser);
		assertEquals("user-1", clientUser.getId());
		assertEquals("jdoe", clientUser.getName());
		assertEquals("contact-1", clientUser.getContactId());
		assertEquals("John Doe", clientUser.getContactName());
		assertEquals("myCustomer", clientUser.getCustomerName());
		assertEquals("dg-1", clientUser.getDataGroupId());

		Map<String, Map<String, Boolean>> permissions = clientUser.getDocumentPermissions();
		assertNotNull(permissions);
		assertTrue(permissions.containsKey("myModule.MyDoc"));
		Map<String, Boolean> docPerms = permissions.get("myModule.MyDoc");
		assertEquals(Boolean.TRUE, docPerms.get("create"));
		assertEquals(Boolean.TRUE, docPerms.get("read"));
		assertEquals(Boolean.TRUE, docPerms.get("update"));
		assertEquals(Boolean.TRUE, docPerms.get("delete"));
	}

	// ---- isInRole DATA_ADMINISTRATOR_ROLE branch ----

	@Test
	@SuppressWarnings("static-method")
	void testIsInRoleDataAdminGrantedToSecurityAdminWithNullDataGroupId() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");

		RoleImpl role = new RoleImpl();
		role.setOwningModule(module);
		role.setName("SecurityAdministrator");

		UserImpl user = new UserImpl();
		// dataGroupId is null by default
		user.addRole(role);
		assertTrue(user.isInRole("admin", "DataAdministrator"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testIsInRoleDataAdminNotGrantedToSecurityAdminWhenDataGroupIdSet() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");

		RoleImpl role = new RoleImpl();
		role.setOwningModule(module);
		role.setName("SecurityAdministrator");

		UserImpl user = new UserImpl();
		user.setDataGroupId("some-group");
		user.addRole(role);
		assertFalse(user.isInRole("admin", "DataAdministrator"));
	}

	// ---- addRole with ContentRestriction / ContentPermission ----

	@Test
	@SuppressWarnings("static-method")
	void testAddRoleWithContentRestrictionAddsRestrictionToUser() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");

		org.skyve.impl.metadata.repository.module.ContentRestriction restriction =
				new org.skyve.impl.metadata.repository.module.ContentRestriction();
		restriction.setDocumentName("User");
		restriction.setAttributeName("photo");

		RoleImpl role = new RoleImpl();
		role.setOwningModule(module);
		role.setName("Restricted");
		role.getContentRestrictions().add(restriction);

		UserImpl user = new UserImpl();
		user.addRole(role);
		// canAccessContent returns false when a restriction key matches
		assertFalse(user.canAccessContent("bizId", "admin", "User", "myCustomer", null, "userId1", "photo"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testAddRoleWithContentPermissionAddsPermissionToUser() {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn("admin");

		org.skyve.impl.metadata.repository.module.ContentPermission permission =
				new org.skyve.impl.metadata.repository.module.ContentPermission();
		permission.setDocumentName("User");
		permission.setAttributeName("photo");

		RoleImpl role = new RoleImpl();
		role.setOwningModule(module);
		role.setName("Permitted");
		role.getContentPermissions().add(permission);

		UserImpl user = new UserImpl();
		user.addRole(role);
		// canAccessContent returns true when a permission key matches
		assertTrue(user.canAccessContent("bizId", "admin", "User", "myCustomer", null, "userId1", "photo"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testPutDocumentPermissionMergesWithExistingPermission() {
		TestUserImpl user = new TestUserImpl();
		// Put an initial permission
		user.callPutDocumentPermission("admin", "User", DocumentPermission._R__G);
		assertNotNull(user.getScope("admin", "User"));
		// Put a second permission for the same document – triggers the merge branch
		user.callPutDocumentPermission("admin", "User", DocumentPermission.CR__G);
		// After merging C____ with _R__G the user still has scope (merged permission)
		assertNotNull(user.getScope("admin", "User"));
	}

	/** Builds a mock metadata Role owned by a mock module, for the isInRole(Role) default method. */
	private static org.skyve.metadata.user.Role metadataRole(String moduleName, String roleName) {
		Module module = mock(Module.class);
		when(module.getName()).thenReturn(moduleName);
		org.skyve.metadata.user.Role role = mock(org.skyve.metadata.user.Role.class);
		when(role.getOwningModule()).thenReturn(module);
		when(role.getName()).thenReturn(roleName);
		return role;
	}

	@Test
	@SuppressWarnings("static-method")
	void testIsInRoleWithRoleDelegatesToOwningModuleAndRoleNames() {
		UserImpl user = spy(new UserImpl());
		doReturn(Boolean.TRUE).when(user).isInRole("admin", "AuditManager");

		assertTrue(user.isInRole(metadataRole("admin", "AuditManager")));
		// a role the user does not hold must not resolve through the same delegation
		assertFalse(user.isInRole(metadataRole("admin", "SecurityAdministrator")));
		assertFalse(user.isInRole(metadataRole("whosin", "AuditManager")));
	}

	/** A compile-time role reference as the generated per-module role enums implement it. */
	private enum TestModuleRole implements org.skyve.metadata.user.ModuleRole {
		AUDIT_MANAGER("admin", "AuditManager"),
		SECURITY_ADMINISTRATOR("admin", "SecurityAdministrator"),
		WHOSIN_AUDIT_MANAGER("whosin", "AuditManager");

		private final String moduleName;
		private final String roleName;

		private TestModuleRole(String moduleName, String roleName) {
			this.moduleName = moduleName;
			this.roleName = roleName;
		}

		@Override
		public String moduleName() {
			return moduleName;
		}

		@Override
		public String roleName() {
			return roleName;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testIsInRoleWithModuleRoleDelegatesToModuleAndRoleNames() {
		UserImpl user = spy(new UserImpl());
		doReturn(Boolean.TRUE).when(user).isInRole("admin", "AuditManager");

		assertTrue(user.isInRole(TestModuleRole.AUDIT_MANAGER));
		// a role the user does not hold must not resolve through the same delegation
		assertFalse(user.isInRole(TestModuleRole.SECURITY_ADMINISTRATOR));
		assertFalse(user.isInRole(TestModuleRole.WHOSIN_AUDIT_MANAGER));
	}

	@Test
	@SuppressWarnings("static-method")
	void testGetScopeWithModuleDocumentDelegatesToModuleAndDocumentNames() {
		UserImpl user = spy(new UserImpl());
		doReturn(DocumentPermissionScope.customer).when(user).getScope("admin", "Contact");

		assertEquals(DocumentPermissionScope.customer, user.getScope(ModuleMemberTestSupport.TestDocument.CONTACT));
	}

	@Test
	@SuppressWarnings({"static-method", "boxing"})
	void canAccessNeverSeesTheAccessesAnotherThreadIsStillDetermining() {
		UserImpl user = userWithListHomes("a", "b");
		UserAccess last = UserAccess.documentAggregate("b", "Contact");
		AtomicBoolean asked = new AtomicBoolean();
		List<Boolean> otherThreadAnswers = new ArrayList<>();

		withListHomes(module -> {
			// once, while this thread has determined module a's accesses but not module b's
			if ("b".equals(module) && asked.compareAndSet(false, true)) {
				otherThreadAnswers.add(CompletableFuture.supplyAsync(() -> user.canAccess(last, "desktop"))
															.orTimeout(10, TimeUnit.SECONDS)
															.join());
			}
		}, () -> assertTrue(user.canAccess(last, "desktop")));

		assertEquals(List.of(Boolean.TRUE), otherThreadAnswers);
	}

	@Test
	@SuppressWarnings("static-method")
	void canAccessKeepsTheAccessesItDetermined() {
		UserImpl user = userWithListHomes("a");
		AtomicInteger determined = new AtomicInteger();

		withListHomes(module -> determined.incrementAndGet(), () -> {
			assertTrue(user.canAccess(UserAccess.documentAggregate("a", "Contact"), "desktop"));
			assertTrue(user.canAccess(UserAccess.documentAggregate("a", "Contact"), "external"));
			assertFalse(user.canAccess(UserAccess.documentAggregate("a", "User"), "desktop"));
		});

		assertEquals(1, determined.get());
	}

	@Test
	@SuppressWarnings("static-method")
	void canAccessDoesNotKeepAccessesDeterminedWhileTheMenusWereCleared() {
		UserImpl user = userWithListHomes("a");
		AtomicBoolean cleared = new AtomicBoolean();
		UserAccess access = UserAccess.documentAggregate("a", "Contact");

		withListHomes(module -> {
			if (cleared.compareAndSet(false, true)) {
				user.clearModuleMenus();
			}
		}, () -> {
			user.canAccess(access, "desktop");
			assertFalse(user.canAccess(access, "desktop"), "The user no longer has any menu");
		});
	}

	@Test
	@SuppressWarnings("static-method")
	void canAccessDoesNotKeepAccessesDeterminedWhileTheMenusAreBeingPut() {
		UserImpl user = userWithListHomes("a");
		UserAccess access = UserAccess.documentAggregate("b", "Contact");

		withListHomes(module -> { /* nothing to see */ }, () -> {
			assertFalse(user.canAccess(access, "desktop"));
			user.putModuleMenu(module("b"), menu());
			assertTrue(user.canAccess(access, "desktop"));
		});
	}

	@Test
	@SuppressWarnings("static-method")
	void canAccessInDevModeDeterminesTheAccessesAgainBeforeRefusing() {
		List<MenuItem> items = new ArrayList<>(); // none to start with
		Menu menu = mock(Menu.class);
		when(menu.getItems()).thenReturn(items);
		UserImpl user = userWithListHomes("a");
		user.putModuleMenu(module("b"), menu);
		UserAccess access = UserAccess.documentAggregate("b", "Contact");
		boolean devMode = UtilImpl.DEV_MODE;
		UtilImpl.DEV_MODE = true;
		try {
			withListHomes(module -> { /* nothing to see */ }, () -> {
				assertFalse(user.canAccess(access, "desktop"));
				items.add(mock(MenuItem.class)); // a change of metadata
				assertTrue(user.canAccess(access, "desktop"));
			});
		}
		finally {
			UtilImpl.DEV_MODE = devMode;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void canAccessInAnyUxUiIsTrueWhenOnlyAnotherUxUiHasTheAccess() {
		ListItem item = new ListItem();
		item.setDocumentName("User");
		item.getUxUis().add("desktop");
		Menu menu = mock(Menu.class);
		when(menu.getItems()).thenReturn(List.of(item));
		UserImpl user = userWithListHomes("a");
		user.putModuleMenu(module("a"), menu);
		UserAccess access = UserAccess.documentAggregate("a", "User");

		withListHomes(module -> { /* nothing to see */ }, () -> {
			assertTrue(user.canAccess(access, "desktop"));
			assertFalse(user.canAccess(access, "external"));
			assertTrue(user.canAccess(access));
			assertTrue(user.canAccess(UserAccess.documentAggregate("a", "Contact"))); // any UX/UI
			assertFalse(user.canAccess(UserAccess.documentAggregate("a", "Audit"))); // none
		});
	}

	@Test
	@SuppressWarnings("static-method")
	void aMenuItemOfADocumentGivesItsDefaultQuerysListByTheNameOfTheQueryAndOfTheDocument() {
		DocumentRef ref = new DocumentRef();
		ref.setDefaultQueryName("qUsers");
		ListItem item = new ListItem();
		item.setDocumentName("User");
		item.getUxUis().add("desktop");
		Menu menu = mock(Menu.class);
		when(menu.getItems()).thenReturn(List.of(item));
		UserImpl user = userWithListHomes("a");
		user.putModuleMenu(module("a"), menu);

		withListHomes(module -> { /* nothing to see */ }, Map.of("Contact", new DocumentRef(), "User", ref), () -> {
			for (UserAccess access : List.of(UserAccess.queryAggregate("a", "qUsers"), UserAccess.documentAggregate("a", "User"))) {
				assertTrue(user.canAccess(access, "desktop"), access.toString());
				assertFalse(user.canAccess(access, "external"), access.toString());
			}
		});
	}

	@Test
	@SuppressWarnings("static-method")
	void aMenuItemOfAModelGivesTheModelAndNotTheListOfItsDocument() {
		ListItem item = new ListItem();
		item.setDocumentName("User");
		item.setModelName("model");
		Menu menu = mock(Menu.class);
		when(menu.getItems()).thenReturn(List.of(item));
		DocumentRef ref = new DocumentRef();
		ref.setDefaultQueryName("qUsers");
		UserAccess list = UserAccess.documentAggregate("a", "User");
		UserAccess model = UserAccess.modelAggregate("a", "User", "model");

		UserImpl withoutDefaultQuery = userWithListHomes("a");
		withoutDefaultQuery.putModuleMenu(module("a"), menu);
		withListHomes(module -> { /* nothing to see */ }, () -> {
			assertTrue(withoutDefaultQuery.canAccess(model, "desktop"));
			assertFalse(withoutDefaultQuery.canAccess(list, "desktop"));
		});
		UserImpl withDefaultQuery = userWithListHomes("a");
		withDefaultQuery.putModuleMenu(module("a"), menu);
		withListHomes(module -> { /* nothing to see */ }, Map.of("Contact", new DocumentRef(), "User", ref), () -> {
			assertTrue(withDefaultQuery.canAccess(model, "desktop"));
			assertTrue(withDefaultQuery.canAccess(UserAccess.queryAggregate("a", "qUsers"), "desktop"), "kept");
			assertFalse(withDefaultQuery.canAccess(list, "desktop"));
		});
	}

	@Test
	@SuppressWarnings("static-method")
	void aMenuItemOfAQueryDoesNotGiveTheListOfItsDocument() {
		ListItem item = new ListItem();
		item.setQueryName("qUsers");
		Menu menu = mock(Menu.class);
		when(menu.getItems()).thenReturn(List.of(item));
		UserImpl user = userWithListHomes("a");
		user.putModuleMenu(module("a"), menu);

		withListHomes(module -> { /* nothing to see */ }, () -> {
			assertTrue(user.canAccess(UserAccess.queryAggregate("a", "qUsers"), "desktop"));
			assertFalse(user.canAccess(UserAccess.documentAggregate("a", "User"), "desktop"));
		});
	}

	@Test
	@SuppressWarnings("static-method")
	void canAccessInAnyUxUiIsTrueWhenAccessControlIsOff() {
		boolean accessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		try {
			assertTrue(new UserImpl().canAccess(UserAccess.documentAggregate("a", "Audit")));
		}
		finally {
			UtilImpl.ACCESS_CONTROL = accessControl;
		}
	}

	/**
	 * A user with a menu in each module.
	 */
	private static UserImpl userWithListHomes(String... moduleNames) {
		UserImpl result = new UserImpl();
		result.setName("fred");
		result.setCustomerName("acme");
		for (String moduleName : moduleNames) {
			result.putModuleMenu(module(moduleName), menu());
		}
		return result;
	}

	/**
	 * Runs with access control on, in a customer whose modules have the Contact list as their home.
	 *
	 * @param onModule	Given the name of each module the customer is asked for.
	 * @param test	What to run.
	 */
	private static void withListHomes(Consumer<String> onModule, Runnable test) {
		// no default queries
		withListHomes(onModule, Map.of("Contact", new DocumentRef(), "User", new DocumentRef()), test);
	}

	/**
	 * Runs with access control on, in a customer whose modules have the Contact list as their home.
	 *
	 * @param onModule	Given the name of each module the customer is asked for.
	 * @param documentRefs	The modules' documents.
	 * @param test	What to run.
	 */
	private static void withListHomes(Consumer<String> onModule, Map<String, DocumentRef> documentRefs, Runnable test) {
		CustomerImpl customer = mock(CustomerImpl.class);
		when(customer.getModule(anyString())).thenAnswer(invocation -> {
			String moduleName = invocation.getArgument(0);
			onModule.accept(moduleName);
			Module result = module(moduleName);
			when(result.getDocumentRefs()).thenReturn(documentRefs);
			return result;
		});
		ProvidedRepository repository = mock(ProvidedRepository.class);
		when(repository.getCustomer("acme")).thenReturn(customer);
		Router router = mock(Router.class);
		when(repository.getRouter()).thenReturn(router);
		ProvidedRepository previousRepository = ProvidedRepositoryFactory.get();
		boolean accessControl = UtilImpl.ACCESS_CONTROL;
		ProvidedRepositoryFactory.set(repository);
		UtilImpl.ACCESS_CONTROL = true;
		try {
			test.run();
		}
		finally {
			UtilImpl.ACCESS_CONTROL = accessControl;
			ProvidedRepositoryFactory.set(previousRepository);
		}
	}

	private static Module module(String name) {
		Module result = mock(Module.class);
		when(result.getName()).thenReturn(name);
		when(result.getHomeRef()).thenReturn(ViewType.list);
		when(result.getHomeDocumentName()).thenReturn("Contact");
		MetaDataQueryDefinition query = mock(MetaDataQueryDefinition.class);
		when(query.getDocumentName()).thenReturn("User");
		when(query.getDocumentModule(any())).thenReturn(result);
		when(result.getNullSafeMetaDataQuery("qUsers")).thenReturn(query);
		Document document = mock(Document.class);
		when(document.getOwningModuleName()).thenReturn(name);
		when(result.getDocument(any(), anyString())).thenReturn(document);
		return result;
	}

	private static Menu menu() {
		Menu result = mock(Menu.class);
		when(result.getItems()).thenReturn(List.of(mock(MenuItem.class))); // an item outside of accesses
		return result;
	}
}
