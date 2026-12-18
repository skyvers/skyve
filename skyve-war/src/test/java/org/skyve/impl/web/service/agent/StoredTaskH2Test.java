package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.list;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.StoredTaskCatalogue;
import org.skyve.impl.agent.DatabaseTaskCatalogue;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.view.ActionImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;

import modules.admin.Group.GroupExtension;
import modules.admin.StoredDefinition.StoredDefinitions;
import modules.admin.User.UserExtension;
import modules.admin.domain.DataGroup;
import modules.admin.domain.Group;
import modules.admin.domain.GroupRole;
import modules.admin.domain.StoredDefinition;
import modules.admin.domain.StoredDefinition.Sharing;
import modules.admin.domain.Task;
import modules.admin.domain.UserRole;
import modules.kitchensink.domain.AgentFixture;
import modules.test.AbstractSkyveTest;

/**
 * Lists, describes and runs stored tasks through the agent service, as agents of users committed to H2 would: a saved
 * task is listed after the file tasks with its owner and never masks a file task, while an agent administrator's
 * override replaces the file task for its customer only, and an invalid override refuses the task without running
 * the file (checklist item 9); a saved task is seen only by those it is shared with (P16, checklist item 11); a task
 * that one user saved and shared runs for another with the other's permissions and no more (checklist item 10);
 * sharing and overriding by an agent are held for a person (checklist item 8); and a file task that calls a saved task
 * is refused.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class StoredTaskH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = TaskFixtures.KITCHEN_SINK;
	private static final String FILE_TASK = "NewAgentFixture";
	private static final String FILE_KEY = KITCHEN_SINK + '.' + FILE_TASK;
	private static final String SHARED = "SharedClaim";
	private static final String TASK_INVALID = DefaultTaskRunner.TASK_INVALID;
	private static final String CAUSE = DefaultTaskRunner.CAUSE_KEY;
	private static final String CODE = AgentToolNames.CODE_KEY;
	private static final String AGENT_ADMINISTRATOR = "admin.AgentAdministrator";
	/** A claim whose reference is the task's name, saved. */
	private static final String CLAIM_STEPS = "<new document=\"AgentFixture\" /><set binding=\"reference\" expression=\"%s\" /><ok />";

	private final Map<String, TaskMetaData> tasks = new LinkedHashMap<>();
	private ProvidedRepository repository;
	private boolean originalAccessControl;
	private boolean addedAgentRole;

	/**
	 * Lets the customer's users use agents, switches access control off and puts a spy of the repository in place that
	 * answers the test's own file tasks beside the kitchen sink's.
	 */
	@BeforeEach
	void agentSession() throws Exception {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		tasks.put(FILE_TASK, TaskFixtures.file(FILE_TASK));
		repository = TaskFixtures.stubTasks(tasks);
	}

	/**
	 * Restores the repository, access control, the customer's agent roles and the test user on the persistence.
	 */
	@AfterEach
	void restore() {
		ProvidedRepositoryFactory.set(repository);
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * A saved task is listed after the file tasks, with its owner and the {@code saved} store, under its own key; one
	 * named as a file task does not mask it: the file task's key still describes the file (decision 43).
	 */
	@Test
	void aSavedTaskIsListedAfterTheFileTasksAndNeverMasksOne() {
		UserExtension alice = agentUser(AGENT_USER, DEV);
		String mine = saved(alice, FILE_TASK, "Mine, named as the file task.", Sharing.none, null);
		String shared = saved(alice, SHARED, "Makes a shared claim.", Sharing.none, null);
		AgentPrincipal agent = AgentFixtures.principal(alice);
		String aliceName = alice.getUserName();

		List<Map<String, Object>> listed = list(AgentFixtures.result(agent, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.MODULE_KEY, KITCHEN_SINK)),
												AgentToolNames.TASKS_KEY);
		Map<String, Object> file = describe(agent, FILE_KEY);
		Map<String, Object> savedOne = describe(agent, mine);

		assertAll(() -> assertEquals(List.of(FILE_KEY, mine, shared), keys(listed)),
					() -> assertEquals("saved", listed.get(1).get(AgentToolNames.STORE_KEY)),
					() -> assertEquals(aliceName, listed.get(1).get(AgentToolNames.OWNER_KEY)),
					() -> assertFalse(listed.get(0).containsKey(AgentToolNames.OWNER_KEY), "a file task has no owner"),
					() -> assertEquals("file", file.get(AgentToolNames.STORE_KEY)),
					() -> assertTrue(String.valueOf(file.get(AgentToolNames.DESCRIPTION_KEY)).startsWith("Creates an agent fixture claim"), file::toString),
					() -> assertEquals("Mine, named as the file task.", savedOne.get(AgentToolNames.DESCRIPTION_KEY)),
					() -> assertEquals(aliceName, savedOne.get(AgentToolNames.OWNER_KEY)),
					() -> assertTrue(mine.startsWith(StoredTaskCatalogue.SAVED_PREFIX + FILE_KEY + '@'), mine));
	}

	/**
	 * An agent administrator's override replaces the file task of its module and name for every user of its customer:
	 * the key describes and lists the override, once; for another customer's override, the file task is the task.
	 */
	@Test
	void anOverrideReplacesTheFileTaskForItsCustomerOnly() throws Exception {
		AgentPrincipal alice = AgentFixtures.principal(agentUser(AGENT_USER, DEV));
		String bizId = override(agentUser(AGENT_USER, AGENT_ADMINISTRATOR, DEV), "Overridden for the customer.");

		Map<String, Object> overridden = describe(alice, FILE_KEY);
		List<Map<String, Object>> listed = list(AgentFixtures.result(alice, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.MODULE_KEY, KITCHEN_SINK)),
												AgentToolNames.TASKS_KEY);
		Map<String, Object> elsewhere;
		sql("update ADM_Task set bizCustomer = 'demo' where bizId = '" + bizId + "'");
		try {
			elsewhere = describe(alice, FILE_KEY);
		}
		finally {
			// the truncate after each test deletes only the test customer's rows
			sql("update ADM_Task set bizCustomer = '" + c.getName() + "' where bizId = '" + bizId + "'");
		}

		assertAll(() -> assertEquals("system", overridden.get(AgentToolNames.STORE_KEY)),
					() -> assertEquals("Overridden for the customer.", overridden.get(AgentToolNames.DESCRIPTION_KEY)),
					() -> assertEquals(List.of(FILE_KEY), keys(listed)),
					() -> assertEquals("system", listed.get(0).get(AgentToolNames.STORE_KEY)),
					() -> assertEquals("file", elsewhere.get(AgentToolNames.STORE_KEY)));
	}

	/**
	 * Every read of the store is the customer's own (S7): another customer's saved rows, private or shared with its
	 * whole customer, and its override, are in no read of an agent administrator of this customer, nor of a plain
	 * user: the share-checked listing, the overrides, all rows (the export and the startup check) and a find by key.
	 * Before they move, the same reads find them, so the reads are not empty for another reason.
	 */
	@Test
	void anotherCustomersRowsAreInNoRead() throws Exception {
		UserExtension aliceUser = agentUser(AGENT_USER, DEV);
		UserExtension adminUser = agentUser(AGENT_USER, AGENT_ADMINISTRATOR, DEV);
		UserExtension bobUser = agentUser(AGENT_USER, DEV);
		String mine = saved(aliceUser, SHARED, "Mine.", Sharing.none, null);
		String ours = saved(aliceUser, "CustomerClaim", "Ours.", Sharing.none, null);
		share(bizId(ours), Sharing.customer, null);
		String overrideId = override(adminUser, "Overridden for the customer.");
		List<String> moved = List.of(bizId(mine), bizId(ours), overrideId);
		User admin = resolved(adminUser);
		User bob = resolved(bobUser);

		List<List<String>> before = reads(admin, bob, mine, ours);
		sql("update ADM_Task set bizCustomer = 'demo' where bizId in ('" + String.join("', '", moved) + "')");
		List<List<String>> after;
		try {
			after = reads(admin, bob, mine, ours);
		}
		finally {
			// the truncate after each test deletes only the test customer's rows
			sql("update ADM_Task set bizCustomer = '" + c.getName() + "' where bizId in ('" + String.join("', '", moved) + "')");
		}

		String oursId = moved.get(1);
		assertAll(() -> assertEquals(List.of(List.of(oursId), List.of(oursId), List.of(overrideId), moved.stream().sorted().toList(), List.of(ours)), before),
					() -> assertEquals(List.of(List.of(), List.of(), List.of(), List.of(), List.of()), after));
	}

	/**
	 * Returns what the store's reads give an administrator and a plain user: the bizIds of the administrator's
	 * share-checked listing, of the plain user's, of the overrides and of all rows (sorted), and the keys of the
	 * private and customer-shared saved tasks that the administrator's find answers.
	 */
	private List<List<String>> reads(User admin, User bob, String mine, String ours) {
		AbstractPersistence persistence = AbstractPersistence.get();
		try {
			persistence.setUser(admin);
			List<String> adminListed = headIds(org.skyve.impl.agent.StoredDefinitionStore.visibleSavedHeads(admin, Task.DOCUMENT_NAME, null, null, null));
			List<String> overrides = headIds(org.skyve.impl.agent.StoredDefinitionStore.systemHeads(Task.DOCUMENT_NAME, null));
			List<String> all = new ArrayList<>();
			for (org.skyve.impl.agent.StoredDefinitionStore.StoredRow row : org.skyve.impl.agent.StoredDefinitionStore.all(Task.DOCUMENT_NAME)) {
				all.add(row.bizId());
			}
			all.sort(null);
			org.skyve.impl.agent.DatabaseTaskCatalogue catalogue = new org.skyve.impl.agent.DatabaseTaskCatalogue();
			List<String> found = new ArrayList<>();
			for (String key : List.of(mine, ours)) {
				if (catalogue.find(admin, key) != null) {
					found.add(key);
				}
			}
			persistence.setUser(bob);
			List<String> bobListed = headIds(org.skyve.impl.agent.StoredDefinitionStore.visibleSavedHeads(bob, Task.DOCUMENT_NAME, null, null, null));
			return List.of(adminListed, bobListed, overrides, all, found);
		}
		finally {
			persistence.setUser(u);
		}
	}

	/** Returns the bizIds of rows a listing read. */
	private static List<String> headIds(List<org.skyve.impl.agent.StoredDefinitionStore.StoredHead> heads) {
		List<String> result = new ArrayList<>(heads.size());
		for (org.skyve.impl.agent.StoredDefinitionStore.StoredHead head : heads) {
			result.add(head.bizId());
		}
		return result;
	}

	/**
	 * A saved task whose module is gone, or whose first new document is gone, stays listed to its owner, is described
	 * invalid naming the problem, and every run is refused {@code taskInvalid} with it, nothing run (P17, S5). A stored
	 * task whose module is gone is seen only by those who can mend it (correctness review 8): its owner and an agent
	 * administrator it is shared with, not another user it is shared with; an override whose module is gone, by agent
	 * administrators only. A private task is still no one else's to see.
	 */
	@Test
	void aSavedTaskWhoseModuleOrFirstDocumentIsGoneIsListedAndRefused() throws Exception {
		UserExtension aliceUser = agentUser(AGENT_USER, DEV);
		UserExtension bob = agentUser(AGENT_USER, DEV);
		UserExtension adminUser = agentUser(AGENT_USER, AGENT_ADMINISTRATOR, DEV);
		String moduleGone = saved(aliceUser, SHARED, "Makes a shared claim.", Sharing.none, null);
		share(bizId(moduleGone), Sharing.customer, null);
		String documentGone = saved(aliceUser, "GoneDocumentClaim", "Makes a claim of a gone document.", Sharing.none, null);
		String overrideGone = override(adminUser, "Overridden.");
		sql("update ADM_Task set bizVersion = bizVersion + 1, module = 'nowhere' where bizId in ('" + bizId(moduleGone) + "', '" + overrideGone + "')");
		sql("update ADM_Task set bizVersion = bizVersion + 1, xml = replace(xml, 'AgentFixture', 'GoneFixture') where bizId = '" + bizId(documentGone) + "'");
		String movedKey = moduleGone.replace(KITCHEN_SINK + '.', "nowhere.");
		String movedOverride = "nowhere." + FILE_TASK;
		AgentConversationClient alice = new AgentConversationClient(u, aliceUser);
		AgentPrincipal alicePrincipal = alice.principal();

		List<String> listed = keys(list(AgentFixtures.result(alicePrincipal, AgentToolNames.SEARCH_TASKS, Map.of()), AgentToolNames.TASKS_KEY));
		List<String> bobListed = keys(list(AgentFixtures.result(AgentFixtures.principal(bob), AgentToolNames.SEARCH_TASKS, Map.of()), AgentToolNames.TASKS_KEY));
		AgentPrincipal admin = AgentFixtures.principal(adminUser);
		List<String> adminListed = keys(list(AgentFixtures.result(admin, AgentToolNames.SEARCH_TASKS, Map.of()), AgentToolNames.TASKS_KEY));
		String bobDescribed = AgentFixtures.call(AgentFixtures.principal(bob), AgentToolNames.DESCRIBE_TASK, Map.of(AgentToolNames.TASK_KEY, movedKey)).code();
		String aliceOverride = AgentFixtures.call(alicePrincipal, AgentToolNames.DESCRIBE_TASK, Map.of(AgentToolNames.TASK_KEY, movedOverride)).code();
		Map<String, Object> adminOverride = describe(admin, movedOverride);
		Map<String, Object> movedDescribed = describe(alicePrincipal, movedKey);
		Map<String, Object> movedRun = assertRefused(run(alice, movedKey, Map.of()), TASK_INVALID);
		Map<String, Object> goneDescribed = describe(alicePrincipal, documentGone);
		Map<String, Object> goneRun = assertRefused(run(alice, documentGone, Map.of()), TASK_INVALID);
		List<Boolean> bobSees = seen(documentGone, bob);

		assertAll(() -> assertTrue(listed.containsAll(List.of(movedKey, documentGone)), listed::toString),
					() -> assertFalse(listed.contains(movedOverride), "an override whose module is gone, to a user who does not administer"),
					() -> assertFalse(bobListed.contains(movedKey), "shared with them, but not theirs to mend"),
					() -> assertEquals("notFound", bobDescribed),
					() -> assertTrue(adminListed.containsAll(List.of(movedKey, movedOverride)), adminListed::toString),
					() -> assertEquals("notFound", aliceOverride),
					() -> assertEquals("module", problems(adminOverride, AgentToolNames.INVALID_KEY).get(0).get(CODE), adminOverride::toString),
					() -> assertEquals(Map.of(AgentToolNames.PATH_KEY, "task", CODE, "module", AgentToolNames.MESSAGE_KEY, "Customer bizhub has no module nowhere"),
										problems(movedDescribed, AgentToolNames.INVALID_KEY).get(0), movedDescribed::toString),
					() -> assertEquals("module", problems(movedRun, DefaultTaskRunner.PROBLEMS_KEY).get(0).get(CODE), movedRun::toString),
					() -> assertEquals("document", problems(goneDescribed, AgentToolNames.INVALID_KEY).get(0).get(CODE), goneDescribed::toString),
					() -> assertEquals("document", problems(goneRun, DefaultTaskRunner.PROBLEMS_KEY).get(0).get(CODE), goneRun::toString),
					() -> assertEquals(List.of(Boolean.FALSE), bobSees, "still private"),
					() -> assertTrue(claims(SHARED).isEmpty(), "nothing ran"));
	}

	/**
	 * A customer whose admin module does not list {@code admin.Task} (its own copy of {@code admin.xml}) has no stored
	 * tasks: its users list and describe the file tasks only, and a saved task's key is no task (fact 9).
	 */
	@Test
	void aCustomerWhoseAdminModuleHasNoTaskDocumentHasFileTasksOnly() throws Exception {
		UserExtension aliceUser = agentUser(AGENT_USER, DEV);
		AgentPrincipal alice = AgentFixtures.principal(aliceUser);
		String mine = saved(aliceUser, SHARED, "Mine.", Sharing.none, null);
		override(agentUser(AGENT_USER, AGENT_ADMINISTRATOR, DEV), "Overridden for the customer.");
		Map<String, Module.DocumentRef> refs = c.getModule("admin").getDocumentRefs();
		Module.DocumentRef ref = refs.remove("Task");
		List<Map<String, Object>> listed;
		Map<String, Object> file;
		AgentAnswer savedOne;
		try {
			listed = list(AgentFixtures.result(alice, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.MODULE_KEY, KITCHEN_SINK)),
							AgentToolNames.TASKS_KEY);
			file = describe(alice, FILE_KEY);
			savedOne = AgentFixtures.call(alice, AgentToolNames.DESCRIBE_TASK, Map.of(AgentToolNames.TASK_KEY, mine));
		}
		finally {
			refs.put("Task", ref);
		}

		assertAll(() -> assertNotNull(ref),
					() -> assertEquals(List.of(FILE_KEY), keys(listed)),
					() -> assertEquals("file", file.get(AgentToolNames.STORE_KEY)),
					() -> assertEquals("notFound", savedOne.code()));
	}

	/**
	 * An override that no longer validates, or whose XML cannot be read, is described invalid and refuses a run
	 * {@code taskInvalid} with its problems; the file task it overrides never runs instead. A change of the row's XML
	 * that changes its version is seen at once.
	 */
	@Test
	void anInvalidOverrideRefusesTheTaskAndNeverRunsTheFile() throws Exception {
		AgentConversationClient alice = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		AgentPrincipal alicePrincipal = alice.principal();
		String bizId = override(agentUser(AGENT_USER, AGENT_ADMINISTRATOR, DEV), "Overridden.");
		Map<String, Object> inputs = Map.of("kind", "travel", "amount", "12.50", "reference", "Override");
		sql("update ADM_Task set bizVersion = bizVersion + 1, xml = '" + xml(FILE_TASK, "creates", "Broken.", "<new document=\"AgentFixture\" /><set binding=\"noSuchBinding\" expression=\"x\" /><ok />") +
				"' where bizId = '" + bizId + "'");

		Map<String, Object> broken = describe(alicePrincipal, FILE_KEY);
		Map<String, Object> refused = assertRefused(run(alice, FILE_KEY, inputs), TASK_INVALID);
		sql("update ADM_Task set bizVersion = bizVersion + 1, xml = '<task' where bizId = '" + bizId + "'");
		Map<String, Object> unreadable = describe(alicePrincipal, FILE_KEY);
		Map<String, Object> unreadableRun = assertRefused(run(alice, FILE_KEY, inputs), TASK_INVALID);
		User resolvedAlice = alicePrincipal.user();
		DatabaseTaskCatalogue catalogue = new DatabaseTaskCatalogue();
		TaskMetaData unreadableKept = overrideTask(catalogue, resolvedAlice);
		TaskMetaData unreadableAgain = overrideTask(catalogue, resolvedAlice);

		assertAll(() -> assertEquals("system", broken.get(AgentToolNames.STORE_KEY)),
					() -> assertEquals("binding", problems(broken, AgentToolNames.INVALID_KEY).get(0).get(CODE), broken::toString),
					() -> assertEquals("binding", problems(refused, DefaultTaskRunner.PROBLEMS_KEY).get(0).get(CODE), refused::toString),
					() -> assertEquals("load", problems(unreadable, AgentToolNames.INVALID_KEY).get(0).get(CODE), unreadable::toString),
					() -> assertEquals("load", problems(unreadableRun, DefaultTaskRunner.PROBLEMS_KEY).get(0).get(CODE), unreadableRun::toString),
					() -> assertTrue(unreadableKept instanceof org.skyve.agent.UnreadableTask, unreadableKept::toString),
					() -> assertSame(unreadableKept, unreadableAgain, "XML that cannot be read is kept as its stand-in, not parsed and logged again (N8)"),
					() -> assertTrue(claims("Override").isEmpty(), "the file task never ran"));
	}

	/**
	 * A task shared with a group is seen by the group's members only.
	 */
	@Test
	void aTaskSharedWithAGroupIsSeenByItsMembers() {
		UserExtension alice = agentUser(AGENT_USER, DEV);
		UserExtension bob = agentUser(AGENT_USER, DEV);
		GroupExtension team = Group.newInstance();
		team.setName("Team " + System.nanoTime());
		GroupRole role = GroupRole.newInstance();
		role.setRoleName(DEV);
		team.addRolesElement(role);
		GroupExtension committed = AgentFixtures.commit(team);
		UserExtension member = AgentFixtures.user("member" + System.nanoTime(), AGENT_USER, DEV);
		member.addGroupsElement(committed);
		UserExtension carol = AgentFixtures.commit(member);
		String key = saved(alice, SHARED, "Makes a shared claim.", Sharing.none, null);
		share(bizId(key), Sharing.group, committed.getBizId());

		assertEquals(List.of(Boolean.TRUE, Boolean.FALSE, Boolean.TRUE), seen(key, alice, bob, carol));
	}

	/**
	 * The search filters saved tasks by text as it does task files, the text's own wildcards matching only themselves;
	 * a saved key that is not {@code saved:<module>.<Name>@<owner>} is no task; the file catalogue on its own lists the
	 * file tasks; a row's task is parsed once per save, so a second search gives the task the first parsed and a save
	 * a new one (S3); the database half's search stops at a limit and applies its caller's test.
	 */
	@Test
	void theSearchFiltersSavedTasksByTextAndAMalformedKeyIsNoTask() {
		UserExtension aliceUser = agentUser(AGENT_USER, DEV);
		String key = saved(aliceUser, SHARED, "Makes a shared claim.", Sharing.none, null);
		AgentPrincipal alice = AgentFixtures.principal(aliceUser);
		Map<String, Object> byText = AgentFixtures.result(alice, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.TEXT_KEY, "shared claim"));
		Map<String, Object> byOtherText = AgentFixtures.result(alice, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.TEXT_KEY, "no such words"));
		Map<String, Object> byWildcard = AgentFixtures.result(alice, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.TEXT_KEY, "d_claim"));
		List<String> malformed = new ArrayList<>();
		for (String bad : List.of("saved:nodot", "saved:kitchensink.@x", "saved:kitchensink.Name@", ".Name", "a.b.c")) {
			malformed.add(AgentFixtures.call(alice, AgentToolNames.DESCRIBE_TASK, Map.of(AgentToolNames.TASK_KEY, bad)).code());
		}
		User resolvedAlice = resolved(aliceUser);
		List<String> files = new ArrayList<>();
		for (org.skyve.agent.TaskEntry entry : new FileTaskCatalogue().search(resolvedAlice, "agent fixture", KITCHEN_SINK, null)) {
			files.add(entry.key());
		}
		String other = saved(aliceUser, "OtherClaim", "Makes another claim.", Sharing.none, null);
		List<String> limited = new ArrayList<>();
		for (org.skyve.agent.TaskEntry stopped : DatabaseTaskCatalogue.search(resolvedAlice, null, KITCHEN_SINK, null, any -> true, 1)) {
			limited.add(stopped.key());
		}
		List<String> notListed = new ArrayList<>();
		for (org.skyve.agent.TaskEntry kept : DatabaseTaskCatalogue.search(resolvedAlice, null, KITCHEN_SINK, null, candidate -> ! candidate.key().equals(other), 5)) {
			notListed.add(kept.key());
		}
		DatabaseTaskCatalogue catalogue = new DatabaseTaskCatalogue();
		TaskMetaData first = only(catalogue.search(resolvedAlice, "shared claim", KITCHEN_SINK, null)).task();
		TaskMetaData second = only(catalogue.search(resolvedAlice, "shared claim", KITCHEN_SINK, null)).task();
		List<String> whole = new ArrayList<>();
		for (org.skyve.agent.TaskEntry entry : new WholeTaskCatalogue().search(resolvedAlice, "shared claim", KITCHEN_SINK, null)) {
			whole.add(entry.key());
		}
		share(bizId(key), Sharing.customer, null);
		TaskMetaData afterShare = only(catalogue.search(resolvedAlice, "shared claim", KITCHEN_SINK, null)).task();
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		Task stored = persistence.retrieve(Task.MODULE_NAME, Task.DOCUMENT_NAME, bizId(key));
		assertNotNull(stored);
		stored.setXml(xml(SHARED, "creates", "Makes a shared claim again.", CLAIM_STEPS.formatted(SHARED)));
		AgentFixtures.commit(stored);
		TaskMetaData afterSave = only(catalogue.search(resolvedAlice, "shared claim", KITCHEN_SINK, null)).task();

		assertAll(() -> assertEquals(List.of(key), keys(list(byText, AgentToolNames.TASKS_KEY))),
					() -> assertEquals(List.of(), keys(list(byOtherText, AgentToolNames.TASKS_KEY))),
					() -> assertEquals(List.of(), keys(list(byWildcard, AgentToolNames.TASKS_KEY)), "the text's _ is no wildcard"),
					() -> assertEquals(List.of("notFound", "notFound", "notFound", "notFound", "notFound"), malformed),
					() -> assertEquals(List.of(FILE_KEY), files),
					() -> assertEquals(List.of(other), limited, "the search stops at the limit, in the catalogue's order"),
					() -> assertEquals(List.of(key), notListed, "the caller's test of each task"),
					() -> assertSame(first, second, "a second search does not parse the row again"),
					() -> assertEquals(List.of(key), whole, "the whole catalogue's search, files and saved tasks, with no limit"),
					() -> assertSame(second, afterShare, "a save that leaves the XML alone is not parsed again"),
					() -> assertNotSame(second, afterSave, "a save of new XML is parsed again"),
					() -> assertEquals("Makes a shared claim again.", afterSave.getDescription()));
	}

	/**
	 * A write of a saved task's XML past Skyve, which leaves {@code bizVersion} as it was, is seen by the next search,
	 * find and run, as the parsed tasks are kept by their XML's content (S6 D25's known limit, decision 176).
	 */
	@Test
	void aWriteOfTheXmlPastSkyveIsSeenThoughItKeepsBizVersion() {
		UserExtension aliceUser = agentUser(AGENT_USER, DEV);
		AgentConversationClient alice = new AgentConversationClient(u, aliceUser);
		String key = saved(aliceUser, SHARED, "Makes a shared claim.", Sharing.none, null);
		String bizId = bizId(key);
		User resolvedAlice = resolved(aliceUser);
		DatabaseTaskCatalogue catalogue = new DatabaseTaskCatalogue();
		String searched = only(catalogue.search(resolvedAlice, null, KITCHEN_SINK, null)).task().getDescription();
		org.skyve.agent.TaskEntry found = catalogue.find(resolvedAlice, key);
		assertNotNull(found);
		String foundDescription = found.task().getDescription();
		int version = bizVersion(bizId);
		sql("update ADM_Task set xml = '" + xml(SHARED, "creates", "Makes a rewritten claim.", CLAIM_STEPS.formatted("Rewritten")) +
				"' where bizId = '" + bizId + "'");

		int versionAfter = bizVersion(bizId);
		String searchedAfter = only(catalogue.search(resolvedAlice, null, KITCHEN_SINK, null)).task().getDescription();
		org.skyve.agent.TaskEntry foundAfter = catalogue.find(resolvedAlice, key);
		assertNotNull(foundAfter);
		String foundAfterDescription = foundAfter.task().getDescription();
		done(run(alice, key, Map.of()));

		assertAll(() -> assertEquals(version, versionAfter, "the write left bizVersion alone"),
					() -> assertEquals(List.of("Makes a shared claim.", "Makes a shared claim."), List.of(searched, foundDescription), "before the write"),
					() -> assertEquals("Makes a rewritten claim.", searchedAfter, "the next search"),
					() -> assertEquals("Makes a rewritten claim.", foundAfterDescription, "the next find"),
					() -> assertEquals(1, claims("Rewritten").size(), "the next run runs the steps written"),
					() -> assertTrue(claims(SHARED).isEmpty(), "not the steps before the write"));
	}

	/**
	 * A rename past Skyve of a row whose XML cannot be read, which leaves the XML and bizVersion alone, is seen by the
	 * next search: its stand-in carries the row's name as it is now, not the one it was parsed under.
	 */
	@Test
	void aRenamePastSkyveOfAnUnreadableRowIsSeen() {
		UserExtension aliceUser = agentUser(AGENT_USER, DEV);
		String bizId = bizId(saved(aliceUser, SHARED, "Makes a shared claim.", Sharing.none, null));
		User resolvedAlice = resolved(aliceUser);
		DatabaseTaskCatalogue catalogue = new DatabaseTaskCatalogue();
		sql("update ADM_Task set xml = '<task' where bizId = '" + bizId + "'");
		TaskMetaData before = only(catalogue.search(resolvedAlice, null, KITCHEN_SINK, null)).task();
		int version = bizVersion(bizId);
		sql("update ADM_Task set name = 'RenamedClaim' where bizId = '" + bizId + "'");

		int versionAfter = bizVersion(bizId);
		TaskMetaData after = only(catalogue.search(resolvedAlice, null, KITCHEN_SINK, null)).task();

		assertAll(() -> assertTrue(before instanceof org.skyve.agent.UnreadableTask, before::toString),
					() -> assertEquals(SHARED, before.getName(), "the stand-in before the rename"),
					() -> assertEquals(version, versionAfter, "the rename left bizVersion alone"),
					() -> assertTrue(after instanceof org.skyve.agent.UnreadableTask, after::toString),
					() -> assertEquals("RenamedClaim", after.getName(), "the stand-in after the rename"));
	}

	/**
	 * A page of {@code searchTasks} counts every task the listing has and parses only its own saved tasks: the file
	 * task first, then the saved tasks in order of module, name and owner; a page past the end is empty; a saved task
	 * on the page that its roles hide from the user is left out of the page but counted (N7 of the phase review).
	 */
	@Test
	void aPageOfTheSearchCountsEveryTaskAndHoldsItsOwn() {
		UserExtension aliceUser = agentUser(AGENT_USER, DEV);
		String alpha = saved(aliceUser, "AlphaClaim", "Makes an alpha claim.", Sharing.none, null);
		String beta = saved(aliceUser, "BetaClaim", "Makes a beta claim.", Sharing.none, null);
		String hidden = saved(aliceUser, "HiddenClaim", "Makes a hidden claim.", Sharing.none, null);
		// a role the user does not hold, which only a write past Skyve gives a saved task, hides it from them
		sql("update ADM_Task set bizVersion = bizVersion + 1, xml = '" +
				xml("HiddenClaim", "creates", "Makes a hidden claim.", CLAIM_STEPS.formatted("HiddenClaim"), "<roles><role name=\"nosuchrole\" /></roles>") +
				"' where bizId = '" + bizId(hidden) + "'");
		String omega = saved(aliceUser, "OmegaClaim", "Makes an omega claim.", Sharing.none, null);
		AgentPrincipal alice = AgentFixtures.principal(aliceUser);
		Map<String, Object> page1 = page(alice, 0, 2);
		Map<String, Object> page2 = page(alice, 2, 2);
		Map<String, Object> page3 = page(alice, 4, 2);
		Map<String, Object> past = page(alice, 9, 2);

		assertAll(() -> assertEquals(List.of(FILE_KEY, alpha), keys(list(page1, AgentToolNames.TASKS_KEY))),
					() -> assertEquals(List.of(Integer.valueOf(5), Boolean.TRUE), List.of(page1.get(AgentToolNames.TOTAL_TASKS_KEY), page1.get(AgentToolNames.MORE_KEY))),
					() -> assertEquals(List.of(beta), keys(list(page2, AgentToolNames.TASKS_KEY)), hidden + " is counted but not shown"),
					() -> assertEquals(Boolean.TRUE, page2.get(AgentToolNames.MORE_KEY)),
					() -> assertEquals(List.of(omega), keys(list(page3, AgentToolNames.TASKS_KEY))),
					() -> assertEquals(Boolean.FALSE, page3.get(AgentToolNames.MORE_KEY)),
					() -> assertEquals(List.of(), keys(list(past, AgentToolNames.TASKS_KEY))),
					() -> assertEquals(List.of(Integer.valueOf(5), Boolean.FALSE), List.of(past.get(AgentToolNames.TOTAL_TASKS_KEY), past.get(AgentToolNames.MORE_KEY))));
	}

	/**
	 * A row that a write past Skyve left without a required column is listed with its problem, and so is one found by
	 * key; a listing of no rows asks for no owners (coverage of the database half's stand-ins).
	 */
	@Test
	void aRowWithoutARequiredColumnIsListedAndFoundWithItsProblem() {
		UserExtension aliceUser = agentUser(AGENT_USER, DEV);
		String nameless = saved(aliceUser, SHARED, "Makes a shared claim.", Sharing.none, null);
		String xmlless = saved(aliceUser, "OtherClaim", "Makes another claim.", Sharing.none, null);
		String xmllessBizId = bizId(xmlless);
		sql("update ADM_Task set bizVersion = bizVersion + 1, name = null where bizId = '" + bizId(nameless) + "'");
		sql("update ADM_Task set bizVersion = bizVersion + 1, xml = null where bizId = '" + xmllessBizId + "'");
		User alice = resolved(aliceUser);
		AbstractPersistence.get().setUser(alice);
		List<String> problems = new ArrayList<>();
		for (org.skyve.agent.TaskEntry entry : DatabaseTaskCatalogue.search(alice, null, KITCHEN_SINK, null, entry -> entry.name().isEmpty(), 5)) {
			problems.add(((org.skyve.agent.UnreadableTask) entry.task()).getProblemMessage());
		}
		org.skyve.agent.TaskEntry found = new DatabaseTaskCatalogue().find(alice, xmlless);
		Map<String, String> noOwners = org.skyve.impl.agent.StoredDefinitionStore.userNames(List.of());

		assertNotNull(found);
		assertAll(() -> assertEquals(List.of("The row has no name, which only a write past Skyve can make"), problems),
					() -> assertEquals("The row has no xml, which only a write past Skyve can make",
										((org.skyve.agent.UnreadableTask) found.task()).getProblemMessage()),
					() -> assertEquals(Map.of(), noOwners));
	}

	/**
	 * A user whose roles hold no {@code admin.Task} privilege (no {@code admin.AgentUser}), but whom the customer lets
	 * use agents, reads a task shared with the whole customer through the catalogue and runs it with their own
	 * permissions, while the Tasks list shows them nothing: the share is the grant (PR question Q1).
	 */
	@Test
	void aUserWithoutTheTaskPrivilegeReadsATaskSharedWithThem() {
		UserExtension owner = agentUser(AGENT_USER, DEV);
		UserExtension plainUser = agentUser(DEV);
		String key = saved(owner, SHARED, "Makes a shared claim.", Sharing.none, null);
		share(bizId(key), Sharing.customer, null);
		boolean canRead = resolved(plainUser).canReadDocument(c.getModule(Task.MODULE_NAME).getDocument(c, Task.DOCUMENT_NAME));

		assertAll(() -> assertFalse(canRead, "no admin.Task privilege"),
					() -> assertEquals(List.of(Boolean.TRUE), seen(key, plainUser), "the catalogue lists and describes it"),
					() -> assertFalse(inTasksList(bizId(key), plainUser), "the Tasks list does not show it"));
	}

	/**
	 * An override whose task file is gone (D10) is still listed under its key, and is described invalid while its name
	 * is not its XML's.
	 */
	@Test
	void anOverrideWhoseFileIsGoneIsStillListed() throws Exception {
		AgentPrincipal alice = AgentFixtures.principal(agentUser(AGENT_USER, DEV));
		String bizId = override(agentUser(AGENT_USER, AGENT_ADMINISTRATOR, DEV), "Overridden.");
		sql("update ADM_Task set name = 'GoneFixture' where bizId = '" + bizId + "'");

		List<Map<String, Object>> listed = list(AgentFixtures.result(alice, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.MODULE_KEY, KITCHEN_SINK)),
												AgentToolNames.TASKS_KEY);
		Map<String, Object> described = describe(alice, KITCHEN_SINK + ".GoneFixture");

		assertAll(() -> assertEquals(List.of(FILE_KEY, KITCHEN_SINK + ".GoneFixture"), keys(listed)),
					() -> assertEquals("system", listed.get(1).get(AgentToolNames.STORE_KEY)),
					() -> assertEquals("name", problems(described, AgentToolNames.INVALID_KEY).get(0).get(CODE), described::toString));
	}

	/**
	 * A row whose name is no longer its XML's (a write past its Bizlet, such as a restore) is described invalid with a
	 * {@code name} problem, and a run refuses it.
	 */
	@Test
	void aRowWhoseNameIsNotItsXmlsIsInvalid() {
		UserExtension aliceUser = agentUser(AGENT_USER, DEV);
		String key = saved(aliceUser, SHARED, "Makes a shared claim.", Sharing.none, null);
		sql("update ADM_Task set name = 'RenamedClaim' where bizId = '" + bizId(key) + "'");
		String renamed = key.replace(SHARED, "RenamedClaim");
		AgentConversationClient alice = new AgentConversationClient(u, aliceUser);

		Map<String, Object> described = describe(alice.principal(), renamed);
		Map<String, Object> refused = assertRefused(run(alice, renamed, Map.of()), TASK_INVALID);

		assertAll(() -> assertEquals("name", problems(described, AgentToolNames.INVALID_KEY).get(0).get(CODE), described::toString),
					() -> assertEquals("task@name", problems(refused, DefaultTaskRunner.PROBLEMS_KEY).get(0).get(AgentToolNames.PATH_KEY), refused::toString),
					() -> assertTrue(claims(SHARED).isEmpty(), "nothing ran"));
	}

	/**
	 * A saved task is seen by an agent (listed, described and run) of its owner, of the user, group or role it is
	 * shared with, and of everyone when shared with the whole customer; by no one else's (P16), an agent
	 * administrator's included (FOR-MIKE-3b 5), who still sees it in the Tasks list. A role sharing that names no
	 * role, or a role without its module (only a write past Skyve makes either), shares with no one.
	 */
	@Test
	void aSavedTaskIsSeenOnlyByThoseItIsSharedWith() {
		UserExtension alice = agentUser(AGENT_USER, DEV);
		UserExtension bob = agentUser(AGENT_USER, DEV);
		UserExtension carol = agentUser(AGENT_USER, DEV);
		UserExtension admin = agentUser(AGENT_USER, AGENT_ADMINISTRATOR, DEV);
		String key = saved(alice, SHARED, "Makes a shared claim.", Sharing.none, null);
		String bizId = bizId(key);
		String bobId = bob.getBizId();

		List<Boolean> asPrivate = seen(key, alice, bob, carol, admin);
		List<Boolean> listedPrivate = List.of(Boolean.valueOf(inTasksList(bizId, admin)), Boolean.valueOf(inTasksList(bizId, bob)));
		share(bizId, Sharing.user, bobId);
		List<Boolean> withBob = seen(key, alice, bob, carol, admin);
		share(bizId, Sharing.role, "admin.AgentAdministrator");
		List<Boolean> withRole = seen(key, alice, bob, carol, admin);
		sql("update ADM_Task set sharedWith = null where bizId = '" + bizId + "'");
		List<Boolean> withNoRole = seen(key, alice, bob, carol, admin);
		sql("update ADM_Task set sharedWith = 'AgentAdministrator' where bizId = '" + bizId + "'");
		List<Boolean> withARoleOfNoModule = seen(key, alice, bob, carol, admin);
		share(bizId, Sharing.customer, null);
		List<Boolean> withCustomer = seen(key, alice, bob, carol, admin);
		Map<String, Object> notFound = assertRefused(AgentFixtures.call(AgentFixtures.principal(bob), AgentToolNames.DESCRIBE_TASK,
																			Map.of(AgentToolNames.TASK_KEY, key.replace(alice.getBizId(), bobId))),
														AgentRefusal.NOT_FOUND);

		assertAll(() -> assertEquals(List.of(Boolean.TRUE, Boolean.FALSE, Boolean.FALSE, Boolean.FALSE), asPrivate),
					() -> assertEquals(List.of(Boolean.TRUE, Boolean.FALSE), listedPrivate, "the administrator's Tasks list has it; bob's has not"),
					() -> assertEquals(List.of(Boolean.TRUE, Boolean.TRUE, Boolean.FALSE, Boolean.FALSE), withBob),
					() -> assertEquals(List.of(Boolean.TRUE, Boolean.FALSE, Boolean.FALSE, Boolean.TRUE), withRole),
					() -> assertEquals(List.of(Boolean.TRUE, Boolean.FALSE, Boolean.FALSE, Boolean.FALSE), withNoRole, "a role sharing with no role"),
					() -> assertEquals(List.of(Boolean.TRUE, Boolean.FALSE, Boolean.FALSE, Boolean.FALSE), withARoleOfNoModule, "a role without its module"),
					() -> assertEquals(List.of(Boolean.TRUE, Boolean.TRUE, Boolean.TRUE, Boolean.TRUE), withCustomer),
					() -> assertNotNull(notFound, "a key of another owner is no task"));
	}

	/**
	 * A task that alice saved and shared runs for bob with bob's permissions and no more (checklist item 10): bob
	 * without create on the claim is refused where the claim would be written, and no claim is written.
	 */
	@Test
	void aSharedTaskRunsForTheUserItIsSharedWithWithTheirPermissionsAndNoMore() {
		UserExtension aliceUser = agentUser(AGENT_USER, DEV);
		AgentConversationClient bobReads = new AgentConversationClient(u, agentUser(AGENT_USER));
		User bobReader = bobReads.principal().user();
		AgentFixtures.permit(bobReader, AgentFixture.DOCUMENT_NAME, DocumentPermission._R__C);
		String readOnly = saved(aliceUser, "ReadOnlyClaim", "Makes a claim bob cannot.", Sharing.user, bobReader.getId(),
									CLAIM_STEPS.formatted("ReadOnlyClaim"));

		Map<String, Object> notCreated = failed(run(bobReads, readOnly, Map.of()));

		assertAll(() -> assertEquals(AgentRefusal.SECURITY, map(notCreated, CAUSE).get(CODE), notCreated::toString),
					() -> assertEquals("steps[2]", notCreated.get(DefaultTaskRunner.STEP_KEY), "refused where it would be written, at ok"),
					() -> assertTrue(claims("ReadOnlyClaim").isEmpty(), "no claim is written"));
	}

	/**
	 * A field that bob, whom alice shared her task with, cannot see is refused for him (checklist item 10: the guard's
	 * {@code invisible}, as the field is on the view, which shows it only to the kitchen sink's role), though alice
	 * sets it in the same task.
	 */
	@Test
	void aSharedTaskRefusesAFieldTheUserItIsSharedWithCannotSee() {
		UserExtension aliceUser = agentUser(AGENT_USER, DEV);
		AgentFixtures.substituteView(c, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, """
				<form>
					<column />
					<row><item><textField binding="reference" /></item></row>
					<row><item><textField binding="notes" visible="{role:kitchensink.dev}" /></item></row>
				</form>
				<actions><defaults /></actions>
				""");
		AgentConversationClient alice = new AgentConversationClient(u, aliceUser);
		AgentConversationClient bobSees = new AgentConversationClient(u, agentUser(AGENT_USER));
		User bobSeer = bobSees.principal().user();
		AgentFixtures.permit(bobSeer, AgentFixture.DOCUMENT_NAME, DocumentPermission.CRUDC);
		String notes = saved(aliceUser, "NotesClaim", "Makes a claim with notes.", Sharing.user, bobSeer.getId(),
								"<new document=\"AgentFixture\" /><set binding=\"reference\" expression=\"NotesClaim\" />" +
									"<set binding=\"notes\" expression=\"Secret\" /><ok />");

		Map<String, Object> notOnView = failed(run(bobSees, notes, Map.of()));
		Map<String, Object> aliceRan = done(run(alice, notes, Map.of()));

		assertAll(() -> assertEquals("invisible", map(notOnView, CAUSE).get(CODE), notOnView::toString),
					() -> assertEquals("steps[2]", notOnView.get(DefaultTaskRunner.STEP_KEY), notOnView::toString),
					() -> assertEquals(1, claims("NotesClaim").size(), aliceRan::toString));
	}

	/**
	 * alice losing the role her shared task needs changes nothing for bob, whom she shared it with and who holds the
	 * role (checklist item 10): the task runs as bob before and after.
	 */
	@Test
	void anOwnerLosingARoleChangesNothingForTheUserATaskIsSharedWith() {
		UserExtension aliceUser = agentUser(AGENT_USER, DEV);
		AgentConversationClient bob = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		String roleTask = saved(aliceUser, "RoleClaim", "Makes a claim for the role.", Sharing.user, bob.principal().user().getId(),
									"<new document=\"AgentFixture\" /><set binding=\"reference\" expression=\"RoleClaim\" /><ok />", "<roles><role name=\"dev\" /></roles>");

		Map<String, Object> before = done(run(bob, roleTask, Map.of()));
		withoutRoles(aliceUser);
		Map<String, Object> after = done(run(bob, roleTask, Map.of()));

		assertAll(() -> assertEquals(AgentToolNames.DONE_STATUS, before.get(AgentToolNames.STATUS_KEY)),
					() -> assertEquals(AgentToolNames.DONE_STATUS, after.get(AgentToolNames.STATUS_KEY), "alice losing her role changes nothing for bob"),
					() -> assertEquals(2, claims("RoleClaim").size()));
	}

	/**
	 * An agent's {@code Share} and {@code Override} are held for a person (checklist item 8): nothing changes until
	 * the person confirms, then the action runs. The person is asked, titled with the task: the share's question names
	 * whom it shares with (its {@code agentConfirm}, formatted against the task as it is, FOR-MIKE-3b 10 (a)); the
	 * override's question says that every user of the customer will run it in place of the file. Each action's own
	 * confirmation text, which the browser shows, is the agent's to confirm first.
	 */
	@Test
	void sharingAndOverridingAreHeldForAPersonWhenAnAgentDoesThem() {
		UserExtension bob = agentUser(AGENT_USER, DEV);
		UserExtension aliceUser = agentUser(AGENT_USER, DEV);
		AgentConversationClient alice = new AgentConversationClient(u, aliceUser);
		String bizId = bizId(saved(aliceUser, SHARED, "Makes a shared claim.", Sharing.none, null));

		String conversation = c(ok(alice.call(AgentToolNames.OPEN, AgentConversationClient.open(Task.MODULE_NAME, Task.DOCUMENT_NAME, bizId))));
		conversation = c(ok(alice.set(conversation, StoredDefinition.sharingPropertyName, "user")));
		conversation = c(ok(alice.set(conversation, StoredDefinition.sharedWithPropertyName, bob.getBizId())));
		Map<String, Object> shareArgs = args(conversation, AgentToolNames.NAME_KEY, "Share", AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentConfirmation shareAsked = confirmation(alice.call(AgentToolNames.ACTION, shareArgs));
		Sharing whileAsked = sharing(bizId);
		ok(alice.confirm(shareAsked.id(), AgentToolNames.ACTION, shareArgs));
		Sharing confirmed = sharing(bizId);

		AgentConversationClient admin = new AgentConversationClient(u, agentUser(AGENT_USER, AGENT_ADMINISTRATOR, DEV));
		String overriding = c(ok(admin.call(AgentToolNames.OPEN, AgentConversationClient.open(Task.MODULE_NAME, Task.DOCUMENT_NAME, null))));
		overriding = c(ok(admin.set(overriding, StoredDefinition.modulePropertyName, KITCHEN_SINK)));
		overriding = c(ok(admin.set(overriding, StoredDefinition.namePropertyName, FILE_TASK)));
		// the action's own confirmation text is the agent's to confirm; the person is then asked
		Map<String, Object> overrideArgs = args(overriding, AgentToolNames.NAME_KEY, "Override", AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentConfirmation overrideAsked = confirmation(admin.call(AgentToolNames.ACTION, overrideArgs));
		int systemRowsWhileAsked = systemRows();
		ok(admin.confirm(overrideAsked.id(), AgentToolNames.ACTION, overrideArgs));

		String bobName = bob.getUserName();
		assertAll(() -> assertEquals("Run Share? This shares Kitchen Sink." + SHARED + " with the user " + bobName + '.', shareAsked.message()),
					() -> assertEquals("Agent Task: Kitchen Sink." + SHARED, shareAsked.title()),
					() -> assertEquals("Run Override? Every user of the customer will run this task in place of the task file. Continue?", overrideAsked.message()),
					() -> assertEquals("Agent Task: Kitchen Sink." + FILE_TASK, overrideAsked.title()),
					() -> assertEquals(Sharing.none, whileAsked, "nothing is shared before the person confirms"),
					() -> assertEquals(Sharing.user, confirmed),
					() -> assertEquals(0, systemRowsWhileAsked, "nothing is overridden before the person confirms"),
					() -> assertEquals(1, systemRows()));
	}

	/**
	 * An agent sets Shared With only to a target the field offers, as the engine checks a combo's value against its
	 * domain: a user past the cap of {@value StoredDefinitions#MAX_SHARE_TARGETS}, whom {@code Share} accepts, is refused
	 * {@code notOffered}; once a person has shared the task with them, the field offers them and the agent's set of them
	 * goes through.
	 */
	@Test
	void anAgentSetsOnlyAnOfferedTargetSoNotOnePastTheCap() {
		Persistence persistence = CORE.getPersistence();
		for (int i = 0; i < StoredDefinitions.MAX_SHARE_TARGETS; i++) {
			persistence.save(AgentFixtures.user(String.format("a%03d", Integer.valueOf(i)), AGENT_USER, DEV));
		}
		AgentFixtures.commit();
		String pastId = AgentFixtures.commit(AgentFixtures.user("zz-past", AGENT_USER, DEV)).getBizId();
		UserExtension aliceUser = agentUser(AGENT_USER, DEV);
		AgentConversationClient alice = new AgentConversationClient(u, aliceUser);
		String bizId = bizId(saved(aliceUser, SHARED, "Makes a shared claim.", Sharing.none, null));

		String conversation = c(ok(alice.call(AgentToolNames.OPEN, AgentConversationClient.open(Task.MODULE_NAME, Task.DOCUMENT_NAME, bizId))));
		conversation = c(ok(alice.set(conversation, StoredDefinition.sharingPropertyName, "user")));
		AgentAnswer pastTheCap = alice.set(conversation, StoredDefinition.sharedWithPropertyName, pastId);
		String pastTheCapCode = pastTheCap.code();
		share(bizId, Sharing.user, pastId);
		String again = c(ok(alice.call(AgentToolNames.OPEN, AgentConversationClient.open(Task.MODULE_NAME, Task.DOCUMENT_NAME, bizId))));
		AgentAnswer theTasksOwn = alice.set(again, StoredDefinition.sharedWithPropertyName, pastId);
		String theTasksOwnCode = theTasksOwn.code();

		assertAll(() -> assertEquals(AgentRefusal.NOT_OFFERED, pastTheCapCode, pastTheCap::message),
					() -> assertNull(theTasksOwnCode, theTasksOwn::message),
					() -> assertEquals(Sharing.user, sharing(bizId)));
	}

	/**
	 * An agent reaches a user past the cap of {@value StoredDefinitions#MAX_SHARE_TARGETS} by setting the search beside
	 * Shared With first: the engine checks its set of Shared With against the choices as the search narrowed them, so the
	 * user it refused {@code notOffered} before the search is accepted after it; the agent's Share is then held, and
	 * shares with that user once the person confirms.
	 */
	@Test
	void anAgentSearchesThenSetsATargetPastTheCapAndAPersonConfirmsTheShare() {
		Persistence persistence = CORE.getPersistence();
		for (int i = 0; i < StoredDefinitions.MAX_SHARE_TARGETS; i++) {
			persistence.save(AgentFixtures.user(String.format("a%03d", Integer.valueOf(i)), AGENT_USER, DEV));
		}
		AgentFixtures.commit();
		String pastId = AgentFixtures.commit(AgentFixtures.user("zz-past", AGENT_USER, DEV)).getBizId();
		UserExtension aliceUser = agentUser(AGENT_USER, DEV);
		AgentConversationClient alice = new AgentConversationClient(u, aliceUser);
		String bizId = bizId(saved(aliceUser, SHARED, "Makes a shared claim.", Sharing.none, null));

		String conversation = c(ok(alice.call(AgentToolNames.OPEN, AgentConversationClient.open(Task.MODULE_NAME, Task.DOCUMENT_NAME, bizId))));
		conversation = c(ok(alice.set(conversation, StoredDefinition.sharingPropertyName, "user")));
		AgentAnswer beforeSearch = alice.set(conversation, StoredDefinition.sharedWithPropertyName, pastId);
		String beforeSearchCode = beforeSearch.code();
		conversation = c(ok(alice.set(conversation, StoredDefinition.shareSearchPropertyName, "zz-p")));
		conversation = c(ok(alice.set(conversation, StoredDefinition.sharedWithPropertyName, pastId)));
		Map<String, Object> shareArgs = args(conversation, AgentToolNames.NAME_KEY, "Share", AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentConfirmation asked = confirmation(alice.call(AgentToolNames.ACTION, shareArgs));
		Sharing whileAsked = sharing(bizId);
		ok(alice.confirm(asked.id(), AgentToolNames.ACTION, shareArgs));
		Task shared = stored(bizId);

		assertAll(() -> assertEquals(AgentRefusal.NOT_OFFERED, beforeSearchCode, beforeSearch::message),
					() -> assertEquals("Run Share? This shares Kitchen Sink." + SHARED + " with the user zz-past.", asked.message()),
					() -> assertEquals(Sharing.none, whileAsked, "nothing is shared before the person confirms"),
					() -> assertEquals(List.of(Sharing.user, pastId), List.of(shared.getSharing(), shared.getSharedWith()), "shared with the user past the cap"));
	}

	/**
	 * The search never widens whom an agent may share with: after a search that matches them, an agent's set of Shared
	 * With to a user of another data group or an inactive user is still refused {@code notOffered}, as the search only
	 * narrows the users P16 offers; a matching active user of the owner's data group is accepted.
	 */
	@Test
	void anAgentsSearchNeverOffersAUserP16Refuses() {
		DataGroup ours = AgentFixtures.dataGroup("Ours");
		DataGroup theirs = AgentFixtures.dataGroup("Theirs");
		AgentFixtures.commit();
		UserExtension other = AgentFixtures.user("match-theirs", AGENT_USER, DEV);
		other.setDataGroup(theirs);
		String otherId = AgentFixtures.commit(other).getBizId();
		UserExtension inactive = AgentFixtures.user("match-inactive", AGENT_USER, DEV);
		inactive.setDataGroup(ours);
		inactive.setInactive(Boolean.TRUE);
		String inactiveId = AgentFixtures.commit(inactive).getBizId();
		UserExtension same = AgentFixtures.user("match-ours", AGENT_USER, DEV);
		same.setDataGroup(ours);
		String sameId = AgentFixtures.commit(same).getBizId();
		UserExtension aliceUser = AgentFixtures.user("alice", AGENT_USER, DEV);
		aliceUser.setDataGroup(ours);
		AgentFixtures.commit(aliceUser);
		AgentConversationClient alice = new AgentConversationClient(u, aliceUser);
		String bizId = bizId(saved(aliceUser, SHARED, "Makes a shared claim.", Sharing.none, null));

		String conversation = c(ok(alice.call(AgentToolNames.OPEN, AgentConversationClient.open(Task.MODULE_NAME, Task.DOCUMENT_NAME, bizId))));
		conversation = c(ok(alice.set(conversation, StoredDefinition.sharingPropertyName, "user")));
		conversation = c(ok(alice.set(conversation, StoredDefinition.shareSearchPropertyName, "match")));
		AgentAnswer otherDataGroup = alice.set(conversation, StoredDefinition.sharedWithPropertyName, otherId);
		String otherDataGroupCode = otherDataGroup.code();
		AgentAnswer inactiveUser = alice.set(conversation, StoredDefinition.sharedWithPropertyName, inactiveId);
		String inactiveUserCode = inactiveUser.code();
		ok(alice.set(conversation, StoredDefinition.sharedWithPropertyName, sameId));

		assertAll(() -> assertEquals(AgentRefusal.NOT_OFFERED, otherDataGroupCode, otherDataGroup::message),
					() -> assertEquals(AgentRefusal.NOT_OFFERED, inactiveUserCode, inactiveUser::message));
	}

	/**
	 * A held action's question is its {@code agentConfirm} formatted against the record only when every part in braces
	 * reads what an agent may see, as plain text: a template naming a {@code secret} attribute is never formatted, and
	 * the action's confirmation text is asked instead; markup in the template or a value is not kept; an action with
	 * neither adds no question.
	 */
	@Test
	void aHeldActionsQuestionFormatsOnlyWhatAnAgentMaySee() {
		UserExtension alice = agentUser(AGENT_USER, DEV);
		alice.setNewPassword("s3cret-value");
		CustomerImpl customer = (CustomerImpl) u.getCustomer();
		PolicyGate gate = new PolicyGate(u, customer, Map.of());
		Document userDocument = customer.getModule(Task.MODULE_NAME).getDocument(customer, modules.admin.domain.User.DOCUMENT_NAME);
		ActionImpl secret = new ActionImpl();
		secret.setConfirmationText("Reset the password?");
		secret.getProperties().put(PolicyGate.AGENT_CONFIRM_PROPERTY, "Set the password of {userName} to {newPassword}?");
		ActionImpl described = new ActionImpl();
		described.getProperties().put(PolicyGate.AGENT_CONFIRM_PROPERTY, "Reset <b>{userName}</b>?");

		String secretQuestion = gate.question(userDocument, alice, secret);
		String describedQuestion = gate.question(userDocument, alice, described);
		String none = gate.question(userDocument, alice, new ActionImpl());

		String aliceName = alice.getUserName();
		assertAll(() -> assertEquals("Reset the password?", secretQuestion, "a secret attribute is never formatted"),
					() -> assertEquals("Reset " + aliceName + '?', describedQuestion),
					() -> assertNull(none));
	}

	/**
	 * A file task that calls a saved task is refused (P18) at its {@code call} as {@code storedCall}, through the whole
	 * catalogue as at a run.
	 */
	@Test
	void aFileTaskThatCallsASavedTaskIsRefused() {
		UserExtension aliceUser = agentUser(AGENT_USER, DEV);
		String key = saved(aliceUser, SHARED, "Makes a shared claim.", Sharing.customer, null);
		tasks.put("CallsSaved", TaskFixtures.task("CallsSaved", "creates", null,
													"<description>Calls a saved task.</description><steps><call task=\"" + key + "\" /></steps>"));
		AgentConversationClient alice = new AgentConversationClient(u, aliceUser);

		Map<String, Object> refused = assertRefused(run(alice, KITCHEN_SINK + ".CallsSaved", Map.of()), TASK_INVALID);

		assertEquals(Map.of(AgentToolNames.PATH_KEY, "steps[0].call@task", CODE, TaskProblem.STORED_CALL, AgentToolNames.MESSAGE_KEY, "A task file may not call a saved task (P18)"),
						problems(refused, DefaultTaskRunner.PROBLEMS_KEY).get(0), refused::toString);
	}

	/**
	 * A saved task's inputs on attributes that {@code test.MappedExtensionSingleStrategy} inherits from its mapped base
	 * save, as the validator finds them polymorphically, and the schema mapper finds them through the base too; one on
	 * an attribute {@code admin.Task} inherits from {@code admin.StoredDefinition} is described with its type (fact 9).
	 */
	@Test
	void anInputOnAnInheritedAttributeSavesAndIsDescribedWithItsType() {
		UserExtension alice = agentUser(AGENT_USER, DEV);
		String mapped = "<inputs><input name=\"flag\" module=\"test\" document=\"MappedExtensionSingleStrategy\" attribute=\"booleanFlag\" />" +
						"<input name=\"count\" module=\"test\" document=\"MappedExtensionSingleStrategy\" attribute=\"normalInteger\" /></inputs>";
		saved(alice, SHARED, "Takes inherited inputs.", Sharing.none, null, CLAIM_STEPS.formatted(SHARED), mapped);
		TaskInput flag = new TaskInput();
		flag.setName("flag");
		flag.setModule("test");
		flag.setDocument("MappedExtensionSingleStrategy");
		flag.setAttribute("booleanFlag");
		String stored = "<inputs><input name=\"enabled\" module=\"admin\" document=\"Task\" attribute=\"enabled\" />" +
						"<input name=\"version\" module=\"admin\" document=\"Task\" attribute=\"version\" /></inputs>";
		String key = saved(alice, "StoredInputs", "Takes a stored task's inputs.", Sharing.none, null, CLAIM_STEPS.formatted("StoredInputs"), stored);

		AttributeType flagType = AttributeSchemas.shape(c, KITCHEN_SINK, null, flag).type();
		Map<String, Object> described = describe(AgentFixtures.principal(alice), key);
		Map<String, Object> properties = map(map(described, AgentToolNames.INPUTS_KEY), "properties");

		assertAll(() -> assertEquals(AttributeType.bool, flagType),
					() -> assertEquals("boolean", map(properties, "enabled").get("type"), properties::toString),
					() -> assertEquals("integer", map(properties, "version").get("type"), properties::toString),
					() -> assertFalse(described.containsKey("invalid"), described::toString));
	}

	// stored tasks

	/**
	 * Saves and commits a saved task of the kitchen sink that makes a claim, owned by a user, shared as given, and
	 * returns its key.
	 */
	private String saved(UserExtension owner, String name, String description, Sharing sharing, String sharedWith) {
		return saved(owner, name, description, sharing, sharedWith, CLAIM_STEPS.formatted(name));
	}

	/**
	 * Saves and commits a saved task of the kitchen sink of steps, owned by a user, shared as given, and returns its
	 * key.
	 */
	private String saved(UserExtension owner, String name, String description, Sharing sharing, String sharedWith, String steps) {
		return saved(owner, name, description, sharing, sharedWith, steps, "");
	}

	/**
	 * Saves and commits a saved task of the kitchen sink of steps with a contract, owned by a user, shared as given,
	 * and returns its key.
	 */
	private String saved(UserExtension owner, String name, String description, Sharing sharing, String sharedWith, String steps, String contract) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(resolved(owner));
		try {
			Task task = Task.newInstance();
			task.setModule(KITCHEN_SINK);
			task.setName(name);
			task.setXml(xml(name, "creates", description, steps, contract));
			task.setSharing(sharing);
			task.setSharedWith(sharedWith);
			Task result = StoredDefinitions.saveByAction(task);
			persistence.commit(false);
			persistence.begin();
			return StoredTaskCatalogue.SAVED_PREFIX + KITCHEN_SINK + '.' + name + '@' + result.getBizUserId();
		}
		finally {
			persistence.setUser(u);
		}
	}

	/**
	 * Makes an agent administrator's override of the kitchen sink's file task, with its description changed, and
	 * returns its bizId.
	 */
	private String override(UserExtension administrator, String description) throws Exception {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(resolved(administrator));
		try {
			Task task = Task.newInstance();
			task.setModule(KITCHEN_SINK);
			task.setName(FILE_TASK);
			String file = XMLMetaData.marshalTask(tasks.get(FILE_TASK), false);
			task.setXml(file.replaceFirst("<description>[^<]*</description>", "<description>" + description + "</description>"));
			Task result = new modules.admin.Task.actions.Override().execute(task, null).getBean();
			persistence.commit(false);
			persistence.begin();
			return result.getBizId();
		}
		finally {
			persistence.setUser(u);
		}
	}

	/** Shares a task as the test's super user would through Share, and commits. */
	private void share(String bizId, Sharing sharing, String sharedWith) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		Task task = persistence.retrieve(Task.MODULE_NAME, Task.DOCUMENT_NAME, bizId);
		assertNotNull(task);
		task.setSharing(sharing);
		task.setSharedWith(sharedWith);
		StoredDefinitions.saveByAction(task);
		persistence.commit(false);
		persistence.begin();
		AbstractPersistence.get().setUser(u);
	}

	/** Returns a task's sharing as committed. */
	private static Sharing sharing(String bizId) {
		return stored(bizId).getSharing();
	}

	/** Returns a task as committed. */
	private static Task stored(String bizId) {
		Persistence p = CORE.getPersistence();
		p.evictAllCached();
		Task task = p.retrieve(Task.MODULE_NAME, Task.DOCUMENT_NAME, bizId);
		assertNotNull(task);
		return task;
	}

	/** Returns the number of system rows. */
	private static int systemRows() {
		Number result = CORE.getPersistence().newSQL("select count(*) from ADM_Task where namespace = 'system'").scalarResult(Number.class);
		assertNotNull(result);
		return result.intValue();
	}

	/** Returns the bizId of a saved task's row from its key. */
	private static String bizId(String key) {
		String result = CORE.getPersistence().newSQL("select bizId from ADM_Task where name = :name and bizUserId = :owner")
										.putParameter("name", key.substring(key.indexOf('.') + 1, key.indexOf('@')), false)
										.putParameter("owner", key.substring(key.indexOf('@') + 1), false)
										.scalarResult(String.class);
		assertNotNull(result, key);
		return result;
	}

	/** Returns a row's {@code bizVersion} as stored. */
	private static int bizVersion(String bizId) {
		Number result = CORE.getPersistence().newSQL("select bizVersion from ADM_Task where bizId = :bizId")
										.putParameter("bizId", bizId, false)
										.scalarResult(Number.class);
		assertNotNull(result, bizId);
		return result.intValue();
	}

	/** Runs SQL and commits. */
	private static void sql(String sql) {
		Persistence p = CORE.getPersistence();
		p.newSQL(sql).execute();
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}

	/** Returns a task's XML. */
	private static String xml(String name, String effect, String description, String steps) {
		return xml(name, effect, description, steps, "");
	}

	/** Returns a task's XML with a contract (inputs, outputs and roles). */
	private static String xml(String name, String effect, String description, String steps, String contract) {
		return "<task xmlns=\"" + XMLMetaData.TASK_NAMESPACE + "\" name=\"" + name + "\" effect=\"" + effect + "\"><description>" + description +
				"</description>" + contract + "<steps>" + steps + "</steps></task>";
	}

	/** Takes every role from a committed user, and commits. */
	private void withoutRoles(UserExtension user) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		UserExtension stored = persistence.retrieve(modules.admin.domain.User.MODULE_NAME, modules.admin.domain.User.DOCUMENT_NAME, user.getBizId());
		assertNotNull(stored);
		List<UserRole> roles = stored.getRoles();
		roles.removeIf(role -> DEV.equals(role.getRoleName()));
		AgentFixtures.commit(stored);
		AbstractPersistence.get().setUser(u);
	}

	/** Resolves a committed user as a sign in does. */
	private static User resolved(UserExtension user) {
		User result = ProvidedRepositoryFactory.getNullSafe().retrieveUser(AgentFixtures.CUSTOMER + '/' + user.getUserName());
		assertNotNull(result);
		return result;
	}

	// calls

	/** Returns whether each user's agent sees a saved task: lists it, describes it, and finds it to run. */
	private static List<Boolean> seen(String key, UserExtension... users) {
		List<Boolean> result = new ArrayList<>(users.length);
		for (UserExtension user : users) {
			AgentPrincipal agent = AgentFixtures.principal(user);
			boolean listed = keys(list(AgentFixtures.result(agent, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.MODULE_KEY, KITCHEN_SINK)),
										AgentToolNames.TASKS_KEY)).contains(key);
			AgentAnswer described = AgentFixtures.call(agent, AgentToolNames.DESCRIBE_TASK, Map.of(AgentToolNames.TASK_KEY, key));
			boolean found = (described.code() == null);
			assertEquals(Boolean.valueOf(listed), Boolean.valueOf(found), key + " listed and described alike for " + user.getUserName());
			result.add(Boolean.valueOf(found));
		}
		return result;
	}

	/** Returns a search's only task. */
	private static org.skyve.agent.TaskEntry only(List<org.skyve.agent.TaskEntry> entries) {
		assertEquals(1, entries.size(), entries::toString);
		return entries.get(0);
	}

	/** Returns the task of the kitchen sink's override of the file task, which must have one. */
	private static TaskMetaData overrideTask(DatabaseTaskCatalogue catalogue, User user) {
		org.skyve.agent.TaskEntry entry = catalogue.override(user, KITCHEN_SINK, FILE_TASK);
		assertNotNull(entry);
		return entry.task();
	}

	/** Returns a page of the kitchen sink's tasks. */
	private static Map<String, Object> page(AgentPrincipal agent, int start, int limit) {
		return AgentFixtures.result(agent, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.MODULE_KEY, KITCHEN_SINK,
																				AgentToolNames.START_KEY, Integer.valueOf(start),
																				AgentToolNames.LIMIT_KEY, Integer.valueOf(limit)));
	}

	/** Describes a task, which must be found. */
	private static Map<String, Object> describe(AgentPrincipal agent, String key) {
		return AgentFixtures.result(agent, AgentToolNames.DESCRIBE_TASK, Map.of(AgentToolNames.TASK_KEY, key));
	}

	/** Runs a task with inputs. */
	private static AgentAnswer run(AgentConversationClient client, String key, Map<String, Object> inputs) {
		Map<String, Object> arguments = new LinkedHashMap<>();
		arguments.put(AgentToolNames.TASK_KEY, key);
		arguments.put(AgentToolNames.INPUTS_KEY, inputs);
		return client.call(AgentToolNames.RUN_TASK, arguments);
	}

	/** Returns a run's result, which must be done. */
	private static Map<String, Object> done(AgentAnswer answer) {
		String code = answer.code();
		assertNull(code, () -> code + ": " + answer.message() + ' ' + answer.detail());
		return Objects.requireNonNull(answer.result());
	}

	/** Returns the result of a run that failed as {@value DefaultTaskRunner#TASK_FAILED}, which it must have. */
	private static Map<String, Object> failed(AgentAnswer answer) {
		return assertRefused(answer, DefaultTaskRunner.TASK_FAILED);
	}

	/** Returns the person's confirmation an answer holds, which must be held. */
	private static AgentConfirmation confirmation(AgentAnswer held) {
		assertRefused(held, AgentRefusal.HUMAN_CONFIRMATION_REQUIRED);
		return Objects.requireNonNull(held.confirmation(), "the person is asked");
	}

	/** Returns the keys of listed tasks. */
	private static List<String> keys(List<Map<String, Object>> listed) {
		List<String> result = new ArrayList<>(listed.size());
		for (Map<String, Object> task : listed) {
			result.add((String) task.get(AgentToolNames.TASK_KEY));
		}
		return result;
	}

	/** Returns a map in a map. */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> map(Map<String, Object> map, String key) {
		return (Map<String, Object>) Objects.requireNonNull(map.get(key), () -> key + " in " + map);
	}

	/** Returns the problems under a key. */
	@SuppressWarnings("unchecked")
	private static List<Map<String, Object>> problems(Map<String, Object> map, String key) {
		return (List<Map<String, Object>>) Objects.requireNonNull(map.get(key), () -> key + " in " + map);
	}

	/**
	 * Indicates whether a user's Tasks list (admin's {@code Task} rows as the user's document permissions scope them)
	 * has a row.
	 */
	private boolean inTasksList(String bizId, UserExtension user) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.evictAllCached();
		persistence.setUser(resolved(user));
		try {
			DocumentQuery query = persistence.newDocumentQuery(Task.MODULE_NAME, Task.DOCUMENT_NAME);
			query.getFilter().addEquals(org.skyve.domain.Bean.DOCUMENT_ID, bizId);
			return ! query.beanResults().isEmpty();
		}
		finally {
			persistence.setUser(u);
		}
	}

	/** Returns the committed claims with a reference. */
	private static List<AgentFixture> claims(String reference) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		DocumentQuery query = persistence.newDocumentQuery(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME);
		query.getFilter().addEquals(AgentFixture.referencePropertyName, reference);
		return query.beanResults();
	}
}
